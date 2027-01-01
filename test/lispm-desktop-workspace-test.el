;;; lispm-desktop-workspace-test.el --- Tests for first-class main-area workspaces -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-workspace)
(require 'lispm-desktop-interface)

(defmacro lispm-desktop-test--with-clean-workspaces (&rest body)
  "Run BODY with an isolated workspace registry and restored window state."
  `(let ((lispm-desktop-workspace--registry nil)
         (lispm-desktop-workspace--active nil)
         (lispm-desktop-workspace--next-id 0)
         (lispm-desktop-workspace--switching nil)
         (lispm-desktop-workspace-after-switch-functions nil)
         (orig-wc (current-window-configuration)))
     (unwind-protect
         (progn ,@body)
       (set-window-configuration orig-wc))))

(ert-deftest lispm-desktop-test-workspace-switch-from-side-window-preserves-chrome ()
  "Switching workspaces while focus is in a left side window never crashes or touches chrome."
  (lispm-desktop-test--with-clean-workspaces
    (let ((b-rings (generate-new-buffer "*lispm assistant@rings-node<2>*"))
          (b-agents (generate-new-buffer "*lispm assistant@agents<5>*"))
          (b-strip (generate-new-buffer " *Emacs*"))
          (b-sidebar (generate-new-buffer "*Agents*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) b-rings)
            (let ((top-win (display-buffer-in-side-window
                            b-strip '((side . top) (slot . 0) (dedicated . t)
                                      (window-parameters . ((no-delete-other-windows . t)
                                                            (no-other-window . t))))))
                  (left-win (display-buffer-in-side-window
                             b-sidebar '((side . left) (slot . -1) (dedicated . t)
                                         (window-parameters . ((no-delete-other-windows . t)
                                                               (no-other-window . t)))))))
              (with-current-buffer b-sidebar
                (insert "rings-node\nagents\nFix Session Transcript\n"))
              (set-window-point left-win 15)
              ;; Create rings-node and agents workspaces while focused in side window
              (lispm-desktop-workspace-activate "rings-node" "/tmp/rings-node")
              (lispm-desktop-workspace-show-alone-in-main b-rings)
              (select-window left-win)
              (should (eq (window-parameter (selected-window) 'window-side) 'left))
              (should (lispm-desktop-workspace-activate "agents" "/tmp/agents"))
              (lispm-desktop-workspace-show-alone-in-main b-agents)
              ;; Switch back to rings-node from side window
              (select-window left-win)
              (should-not (lispm-desktop-workspace-activate "rings-node" "/tmp/rings-node"))
              (should (eq top-win (get-buffer-window b-strip)))
              (should (eq left-win (get-buffer-window b-sidebar)))
              (should (= (window-point left-win) 15))
              (should (eq (window-buffer (car (lispm-desktop-platinum-main-windows))) b-rings))
              ;; Switch back to agents from side window
              (select-window left-win)
              (should-not (lispm-desktop-workspace-activate "agents" "/tmp/agents"))
              (should (eq top-win (get-buffer-window b-strip)))
              (should (eq left-win (get-buffer-window b-sidebar)))
              (should (eq (window-buffer (car (lispm-desktop-platinum-main-windows))) b-agents))))
        (dolist (b (list b-rings b-agents b-strip b-sidebar))
          (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest lispm-desktop-test-workspace-snapshot-excludes-side-windows ()
  "Workspace layout snapshot contains only main-area windows, never side windows."
  (lispm-desktop-test--with-clean-workspaces
    (let ((b1 (generate-new-buffer "*ws-main-1*"))
          (b2 (generate-new-buffer "*ws-main-2*"))
          (b-side (generate-new-buffer "*Agents*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) b1)
            (let ((w2 (split-window-right)))
              (set-window-buffer w2 b2))
            (display-buffer-in-side-window b-side '((side . left) (slot . -1) (dedicated . t)))
            (lispm-desktop-workspace-activate "proj-a" "/tmp/proj-a")
            (let* ((ws (lispm-desktop-workspace-snapshot))
                   (printed (prin1-to-string (lispm-desktop-workspace-layout ws))))
              (should (string-match-p "\\*ws-main-1\\*" printed))
              (should (string-match-p "\\*ws-main-2\\*" printed))
              (should-not (string-match-p "\\*Agents\\*" printed))
              (should-not (string-match-p "window-side" printed))))
        (dolist (b (list b1 b2 b-side))
          (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest lispm-desktop-test-workspace-buffer-scoping-and-close ()
  "Workspaces isolate member buffers, include shared buffers, and close cleanly."
  (lispm-desktop-test--with-clean-workspaces
    (let ((b1 (generate-new-buffer "*ws-buf-1*"))
          (b2 (generate-new-buffer "*ws-buf-2*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) b1)
            (lispm-desktop-workspace-activate "alpha" "/tmp/alpha")
            (lispm-desktop-workspace-show-alone-in-main b1)
            (lispm-desktop-workspace-activate "beta" "/tmp/beta")
            (lispm-desktop-workspace-show-alone-in-main b2)
            (should (memq b2 (lispm-desktop-workspace-buffers)))
            (should-not (memq b1 (lispm-desktop-workspace-buffers)))
            (should (lispm-desktop-workspace-buffer-p (get-buffer-create "*scratch*")))
            (should (lispm-desktop-workspace-close "beta"))
            (should-not (lispm-desktop-workspace-find "beta"))
            (should (equal (lispm-desktop-workspace-current-name) "Home")))
        (dolist (b (list b1 b2))
          (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest lispm-desktop-test-workspace-switch-from-main-restores-saved-focus ()
  "Switching from the main area restores focus to the target workspace's primary pane."
  (lispm-desktop-test--with-clean-workspaces
    (let ((b1 (generate-new-buffer "*ws-focus-1*"))
          (b2 (generate-new-buffer "*ws-focus-2*"))
          (b3 (generate-new-buffer "*ws-focus-3*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) b1)
            (let ((w2 (split-window-right)))
              (set-window-buffer w2 b2)
              (select-window w2))
            ;; Snapshot "Home" with right pane b2 selected, switch to "other"
            (lispm-desktop-workspace-activate "other" "/tmp/other")
            (lispm-desktop-workspace-show-alone-in-main b3)
            (should (eq (window-buffer (selected-window)) b3))
            ;; Switch back to "Home" from main area -> b2 should be selected
            (lispm-desktop-workspace-activate "Home")
            (should (eq (window-buffer (selected-window)) b2)))
        (dolist (b (list b1 b2 b3))
          (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest lispm-desktop-test-workspace-converge-recovers-side-only-frame ()
  "Converging main leaf recovers cleanly from a corrupted side-window-only frame."
  (lispm-desktop-test--with-clean-workspaces
    (delete-other-windows)
    (set-window-parameter (selected-window) 'window-side 'left)
    (should-not (lispm-desktop-platinum-main-windows))
    (let ((leaf (lispm-desktop-workspace--converge-main-leaf)))
      (should (window-live-p leaf))
      (should-not (window-parameter leaf 'window-side))
      (should (eq leaf (window-main-window))))))

(ert-deftest lispm-desktop-test-workspace-mount-and-project-switch ()
  "Host mount restores active workspace main area; project switch routes to registry."
  (lispm-desktop-test--with-clean-workspaces
    (let ((b1 (generate-new-buffer "*ws-mount-1*"))
          (b2 (generate-new-buffer "*ws-mount-2*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) b1)
            (let ((w2 (split-window-right)))
              (set-window-buffer w2 b2))
            (lispm-desktop-workspace--on-project-switch "/tmp/my-project/")
            (should (equal (lispm-desktop-workspace-current-name) "my-project"))
            (should (equal (lispm-desktop-workspace-project-root
                            (lispm-desktop-workspace-current))
                           "/tmp/my-project"))
            (lispm-desktop-workspace-snapshot)
            (delete-other-windows)
            (set-window-buffer (selected-window) (get-buffer-create "*scratch*"))
            (lispm-desktop-workspace-mount (selected-frame))
            (should (equal (mapcar #'window-buffer (lispm-desktop-platinum-main-windows))
                           (list b1 b2))))
        (dolist (b (list b1 b2))
          (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest lispm-desktop-test-workspace-import-tabs-skips-shell-surfaces ()
  "Importing legacy `tab-bar' tabs adds Editor workspaces and ignores shell tabs."
  (lispm-desktop-test--with-clean-workspaces
    (let ((lispm-desktop-workspace-shell-names '("Browser"))
          (lispm-desktop-tab-name "Desktop")
          (tab-bar-tabs-function
           (lambda (&optional _)
             '((tab (name . "Desktop"))
               (tab (name . "Browser"))
               (tab (name . "Home"))
               (tab (name . "rings-node"))
               (tab (name . "agents"))))))
      (lispm-desktop-workspace-import-tabs)
      (should (equal (lispm-desktop-workspace-names) '("Home" "rings-node" "agents"))))))

(ert-deftest lispm-desktop-test-workspace-disambiguates-same-basename-projects ()
  "Two projects sharing a basename get distinct workspace names and roots."
  (lispm-desktop-test--with-clean-workspaces
    (pcase-let* ((`(,ws1 . ,fresh1) (lispm-desktop-workspace-ensure "app" "/tmp/work/app"))
                 (`(,ws2 . ,fresh2) (lispm-desktop-workspace-ensure "app" "/tmp/personal/app"))
                 (`(,ws3 . ,fresh3) (lispm-desktop-workspace-ensure "app" "/tmp/work/app")))
      (should fresh1)
      (should fresh2)
      (should-not fresh3)
      (should (eq ws1 ws3))
      (should-not (eq ws1 ws2))
      (should (equal (lispm-desktop-workspace-name ws1) "app"))
      (should (equal (lispm-desktop-workspace-name ws2) "personal/app")))))

(ert-deftest lispm-desktop-test-workspace-project-switch-targets-editor-frame ()
  "Project switch activates the Editor frame instead of mutating a foreign frame."
  (lispm-desktop-test--with-clean-workspaces
    (let ((activated nil)
          (target-frame nil))
      (cl-letf (((symbol-function 'lispm-desktop-editor-activate)
                 (lambda () (setq activated t)))
                ((symbol-function 'lispm-desktop-editor-frame)
                 (lambda () 'editor-frame))
                ((symbol-function 'lispm-desktop-workspace-activate)
                 (lambda (name root &optional frame)
                   (setq target-frame (list name root frame)))))
        (lispm-desktop-workspace--on-project-switch "/tmp/demo/")
        (should activated)
        (should (equal target-frame '("demo" "/tmp/demo" editor-frame)))))))

(ert-deftest lispm-desktop-test-workspace-setup-and-teardown-advice ()
  "Setup installs removable project-switch advice and imports legacy tabs."
  (lispm-desktop-test--with-clean-workspaces
    (let ((lispm-desktop-workspace-shell-names '("Browser"))
          (lispm-desktop-tab-name "Desktop")
          (tab-bar-tabs-function
           (lambda (&optional _) '((tab (name . "Desktop")) (tab (name . "legacy-proj"))))))
      (cl-letf (((symbol-function 'lispm-desktop-editor-frame) #'selected-frame))
        (unwind-protect
            (progn
              (lispm-desktop-workspace-setup)
              (should (advice-member-p #'lispm-desktop-workspace--on-project-switch
                                       'project-switch-project))
              (should (lispm-desktop-workspace-find "legacy-proj")))
          (lispm-desktop-workspace-teardown))
        (should-not (advice-member-p #'lispm-desktop-workspace--on-project-switch
                                     'project-switch-project))))))

(ert-deftest lispm-desktop-test-workspace-import-backfills-root-before-disambiguation ()
  "Imported rootless tab binds its first project root so later same-name projects split."
  (lispm-desktop-test--with-clean-workspaces
    (let ((lispm-desktop-workspace-shell-names nil)
          (lispm-desktop-tab-name "Desktop")
          (tab-bar-tabs-function (lambda (&optional _) '((tab (name . "app"))))))
      (lispm-desktop-workspace-import-tabs)
      (pcase-let* ((`(,ws1 . ,fresh1) (lispm-desktop-workspace-ensure "app" "/tmp/work/app"))
                   (`(,ws2 . ,fresh2) (lispm-desktop-workspace-ensure "app" "/tmp/personal/app")))
        (should-not fresh1)
        (should fresh2)
        (should (equal (lispm-desktop-workspace-project-root ws1) "/tmp/work/app"))
        (should (equal (lispm-desktop-workspace-project-root ws2) "/tmp/personal/app"))
        (should (equal (lispm-desktop-workspace-name ws2) "personal/app"))))))

(provide 'lispm-desktop-workspace-test)
;;; lispm-desktop-workspace-test.el ends here
