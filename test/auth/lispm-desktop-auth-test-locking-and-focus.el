;;; lispm-desktop-auth-test-locking-and-focus.el --- Locking and focus tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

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

;; Loaded by lispm-desktop-auth-test.el after the shared fixtures.

;;; Code:

(defvar lispm-auth-password-function)
(defvar lispm-auth-page-windowed)
(defvar lispm-desktop--set-up)
(defvar lispm-desktop-setup--in-progress)
(defvar lispm-desktop--screen)

(ert-deftest lispm-desktop-auth-test-auto-lock-triggers-lock-screen ()
  "When auto-lock locks the store in an interactive Desktop session, the lock screen opens."
  (let ((noninteractive nil)
        (lispm-desktop--set-up t)
        (lispm-desktop-setup--in-progress nil)
        (lispm-desktop-auth--locking nil)
        (locked t)
        (requires-pw t)
        (lock-screen-shown 0))
    (cl-letf (((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_) requires-pw))
              ((symbol-function 'lispm-desktop-auth--lock-screen)
               (lambda () (setq lock-screen-shown (1+ lock-screen-shown)))))
      (lispm-desktop-auth--on-auto-lock)
      (should (= lock-screen-shown 1))
      ;; If desktop does not require password, auto-lock leaves the UI unlocked
      ;; (on-demand prompts will use the floating dialog via `lispm-desktop-auth--around-page-read').
      (setq requires-pw nil)
      (lispm-desktop-auth--on-auto-lock)
      (should (= lock-screen-shown 1)))))

(ert-deftest lispm-desktop-auth-test-dialog-raises-above-modals ()
  "Auth floating dialog sets `top-visible' above modal forms and raises itself."
  (let ((noninteractive nil)
        (lispm-desktop-auth--minibuffer-password nil)
        (lispm-auth-password-function #'ignore)
        (lispm-desktop-form--modal-stack '(m1 m2))
        (captured-params nil)
        (actions nil)
        (fake-frame 'auth-dialog-frame)
        (fake-screen 'desktop-screen))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'lispm-desktop-apps-screen) (lambda () fake-screen))
              ((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'framep) (lambda (f) (memq f (list fake-screen fake-frame))))
              ((symbol-function 'frame-live-p) (lambda (f) (memq f (list fake-screen fake-frame))))
              ((symbol-function 'frame-visible-p) (lambda (f) (eq f fake-screen)))
              ((symbol-function 'frame-pixel-width) (lambda (_) 1200))
              ((symbol-function 'frame-pixel-height) (lambda (_) 800))
              ((symbol-function 'lispm-desktop-auth--setup-page-palette) (lambda () nil))
              ((symbol-function 'lispm-ui-grey) (lambda (&rest _) "#dddddd"))
              ((symbol-function 'make-frame)
               (lambda (params) (setq captured-params params) fake-frame))
              ((symbol-function 'frame-root-window) (lambda (_) nil))
              ((symbol-function 'window-live-p) (lambda (_) nil))
              ((symbol-function 'lispm-ui-popup-set-size) #'ignore)
              ((symbol-function 'make-frame-visible)
               (lambda (f &rest _) (push (list 'visible f) actions)))
              ((symbol-function 'raise-frame)
               (lambda (f) (push (list 'raise f) actions)))
              ((symbol-function 'select-frame-set-input-focus)
               (lambda (f &rest _) (push (list 'focus f) actions)))
              ((symbol-function 'select-frame) #'ignore)
              ((symbol-function 'delete-frame) #'ignore)
              ((symbol-function 'select-window) #'ignore))
      (should (eq 'ok (lispm-desktop-auth--call-in-dialog-1 (lambda () 'ok))))
      (should (> (alist-get 'top-visible captured-params) (+ 30 (* 5 2))))
      (should (equal (nreverse actions)
                     `((visible ,fake-frame)
                       (raise ,fake-frame)
                       (focus ,fake-frame)))))))

(ert-deftest lispm-desktop-auth-test-cancelled-signals-distinct-user-error ()
  "Startup unlock cancellation signals `lispm-desktop-auth-cancelled' (a `user-error')."
  (should (memq 'user-error (get 'lispm-desktop-auth-cancelled 'error-conditions)))
  (let ((noninteractive nil)
        (lispm-desktop-auth--minibuffer-password nil))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-desktop-auth-ensure-service) (lambda () "/service"))
              ((symbol-function 'lispm-auth-start-apps) (lambda (_) nil))
              ((symbol-function 'lispm-auth-start-app) (lambda (_ &optional _) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () t))
              ((symbol-function 'lispm-auth-store-exists-p) (lambda () t))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_) t))
              ((symbol-function 'lispm-desktop-auth--open-startup-store) #'ignore))
      (should-error (lispm-desktop-auth-setup) :type 'lispm-desktop-auth-cancelled)
      (should-error (lispm-desktop-auth-setup) :type 'user-error)
      (should-error (lispm-desktop-auth-start-lispm) :type 'lispm-desktop-auth-cancelled))))

(ert-deftest lispm-desktop-auth-test-reset-store-translations-and-command ()
  "Store reset strings translate cleanly and `lispm-desktop-auth-reset-store' delegates."
  (let ((lispm-desktop-language "zh-Hans")
        (reset-calls 0))
    (should (equal (lispm-desktop-auth--tr "C-r resets the store") "C-r 重置密钥库"))
    (should (equal (lispm-desktop-auth--tr "LispM Auth: store reset cancelled.")
                   "LispM Auth：已取消重置密钥库。"))
    (should (equal (lispm-desktop-auth--tr "LispM Auth: the secret store has been reset.")
                   "LispM Auth：密钥库已重置。"))
    (cl-letf (((symbol-function 'lispm-desktop-auth-ensure) (lambda () t))
              ((symbol-function 'lispm-auth-store-exists-p) (lambda () t))
              ((symbol-function 'lispm-auth-reset-store)
               (lambda () (setq reset-calls (1+ reset-calls)) t)))
      (should (lispm-desktop-auth--page-resettable-p '(:stage single :reset t)))
      (should-not (lispm-desktop-auth--page-resettable-p '(:stage new)))
      (lispm-desktop-auth-reset-store)
      (should (= reset-calls 1)))))

(ert-deftest lispm-desktop-auth-test-fullscreen-lock-over-session-split-and-strip ()
  "Full-screen lock replaces a 2-column `[Session | File]' split and `*Emacs*'
strip with a single sole ` *LispM Password*' window, suppresses chrome
re-insertion while locked, and restores the split on unlock."
  (require 'lispm-auth)
  (require 'lispm-desktop-interface)
  (require 'lispm-desktop-editor)
  (lispm-desktop-auth-ensure)
  (save-window-excursion
    (set-frame-size (selected-frame) 120 36)
    (delete-other-windows)
    (let* ((display-buffer-alist
            '((lispm-desktop-main-area--astray-p lispm-desktop-main-area-display-file)
              (lispm-desktop-main-area--session-p lispm-desktop-main-area-display-session)))
           (switch-to-buffer-obey-display-actions t)
           (switch-to-buffer-in-dedicated-window 'pop)
           (session-buf (get-buffer-create " *test-session-chat*"))
           (file-buf (get-buffer-create " *test-edited-file*"))
           (strip-buf (get-buffer-create lispm-desktop-editor-strip-buffer-name))
           (page-buf (get-buffer-create " *LispM Password*"))
           (tmp-file (make-temp-file "lispm-lock-split-test-")))
      (unwind-protect
          (progn
            (with-current-buffer session-buf
              (setq-local lispm-desktop-conversation-buffer t))
            (with-current-buffer file-buf
              (setq buffer-file-name tmp-file))
            (with-current-buffer strip-buf
              (lispm-desktop-editor-strip-mode))
            (let* ((left-win (selected-window))
                   (right-win (split-window left-win nil 'right)))
              (set-window-buffer left-win session-buf)
              (set-window-buffer right-win file-buf)
              (display-buffer-in-side-window
               strip-buf '((side . top) (slot . 0) (window-height . 2) (dedicated . t)
                           (window-parameters (no-delete-other-windows . t)
                                              (no-other-window . t))))
              (select-window left-win)
              (should (= (length (window-list nil 'no-mini)) 3))
              ;; `lispm-desktop-main-area--astray-p' must exclude Auth and installer screens
              ;; even when `display-buffer-same-window' is requested from a session window.
              (with-current-buffer page-buf
                (lispm-auth-page-mode))
              (should-not (lispm-desktop-main-area--astray-p
                           page-buf '(display-buffer-same-window)))
              (let ((inst-buf (get-buffer-create " *LispM installation*"))
                    (asst-buf (get-buffer-create " *LispM Setup Assistant*")))
                (unwind-protect
                    (progn
                      (should-not (lispm-desktop-main-area--astray-p
                                   inst-buf '(display-buffer-same-window)))
                      (should-not (lispm-desktop-main-area--astray-p
                                   asst-buf '(display-buffer-same-window))))
                  (kill-buffer inst-buf)
                  (kill-buffer asst-buf)))
              ;; Trigger full-screen lock page show.
              (let ((noninteractive nil)
                    (lispm-auth-page-windowed nil)
                    (lispm-desktop-auth--locking t)
                    (page (list :buffer page-buf :frame nil
                                :window-configuration nil
                                :frame-parameters nil
                                :password "" :first nil :stage 'single)))
                (cl-letf (((symbol-function 'redisplay) #'ignore))
                  (lispm-auth--page-show page))
                (should (= (length (window-list nil 'no-mini)) 1))
                (should (eq (window-buffer (selected-window)) page-buf))
                (should-not (get-buffer-window strip-buf))
                ;; `lispm-desktop-editor--keep-chrome' must NOT re-add `*Emacs*' while locked
                ;; or while ` *LispM Password*' is displayed on the frame.
                (cl-letf (((symbol-function 'lispm-desktop-editor--in-workspace-p) #'always)
                          ((symbol-function 'lispm-desktop-apps-screen-p) #'always))
                  (lispm-desktop-editor--keep-chrome)
                  (should (= (length (window-list nil 'no-mini)) 1))
                  (should-not (get-buffer-window strip-buf))
                  (let ((lispm-desktop-auth--locking nil))
                    (lispm-desktop-editor--keep-chrome)
                    (should (= (length (window-list nil 'no-mini)) 1))
                    (should-not (get-buffer-window strip-buf))))
                ;; Unlocking restores both the 2-column split and `*Emacs*' strip.
                (lispm-auth--page-hide page)
                (should (= (length (window-list nil 'no-mini)) 3))
                (should (window-live-p (get-buffer-window session-buf)))
                (should (window-live-p (get-buffer-window file-buf)))
                (should (window-live-p (get-buffer-window strip-buf))))))
        (ignore-errors (delete-file tmp-file))
        (dolist (b (list page-buf strip-buf file-buf session-buf))
          (when (buffer-live-p b)
            (with-current-buffer b (set-buffer-modified-p nil))
            (kill-buffer b)))))))

(ert-deftest lispm-desktop-auth-test-on-demand-prompt-uses-dialog-across-frames ()
  "After desktop setup, on-demand password prompts open in the modal dialog
even from Coherence or non-screen frames, while fullscreen lock stays fullscreen."
  (let ((noninteractive nil)
        (lispm-auth-page-windowed nil)
        (lispm-desktop--set-up t)
        (lispm-desktop-setup--in-progress nil)
        (lispm-desktop--screen 'main-screen)
        (dialog-calls 0))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'selected-frame) (lambda () 'coherence-window-frame))
              ((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () nil))
              ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
              ((symbol-function 'frame-parameter)
               (lambda (f key)
                 (and (eq f 'coherence-window-frame)
                      (eq key 'lispm-desktop-out)
                      'main-screen)))
              ((symbol-function 'lispm-desktop-auth--call-in-dialog)
               (lambda (fn) (setq dialog-calls (1+ dialog-calls)) (funcall fn))))
      (should (equal "pw"
                     (lispm-desktop-auth--around-page-read
                      (lambda (&rest _) "pw") "Prompt: " nil nil)))
      (should (= dialog-calls 1))
      ;; Fullscreen lock (`lispm-auth--force-fullscreen' or `lispm-desktop-auth--locking')
      ;; bypasses the 520x240 dialog.
      (let ((lispm-auth-force-fullscreen t)
            (lispm-auth--force-fullscreen t))
        (lispm-desktop-auth--around-page-read
         (lambda (&rest _) "pw") "Prompt: " nil nil))
      (should (= dialog-calls 1)))))

(ert-deftest lispm-desktop-auth-test-lock-screen-hides-descendants-and-coherence ()
  "Locking hides descendant child frames and app windows, temporarily unhides
a Coherence-hidden screen with `tab-bar-lines' 0, and restores them on unlock."
  (let* ((noninteractive nil)
         (locked t)
         (screen 'desktop-screen)
         (app-win 'coherence-app)
         (strip-child 'control-strip-frame)
         (scroll-child 'scrollbar-frame)
         (visibility (list (cons screen 'icon)
                           (cons app-win t)
                           (cons strip-child t)
                           (cons scroll-child t)))
         (params (list (cons screen
                             (list (cons 'lispm-desktop-hidden '(:undecorated t))
                                   (cons 'undecorated nil)
                                   (cons 'tab-bar-lines 1)))))
         (during-lock nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'selected-frame) (lambda () app-win))
              ((symbol-function 'lispm-desktop-auth--screen) (lambda () screen))
              ((symbol-function 'framep)
               (lambda (f) (memq f (list screen app-win strip-child scroll-child))))
              ((symbol-function 'frame-live-p)
               (lambda (f) (memq f (list screen app-win strip-child scroll-child))))
              ((symbol-function 'frame-list)
               (lambda () (list screen app-win strip-child scroll-child)))
              ((symbol-function 'frame-parent)
               (lambda (f) (and (memq f (list strip-child scroll-child)) screen)))
              ((symbol-function 'frame-visible-p)
               (lambda (f) (alist-get f visibility)))
              ((symbol-function 'frame-parameter)
               (lambda (f k) (alist-get k (alist-get f params))))
              ((symbol-function 'set-frame-parameter)
               (lambda (f k v) (setf (alist-get k (alist-get f params)) v)))
              ((symbol-function 'make-frame-visible)
               (lambda (f) (setf (alist-get f visibility) t)))
              ((symbol-function 'make-frame-invisible)
               (lambda (f &rest _) (setf (alist-get f visibility) nil)))
              ((symbol-function 'iconify-frame)
               (lambda (f) (setf (alist-get f visibility) 'icon)))
              ((symbol-function 'raise-frame) #'ignore)
              ((symbol-function 'select-frame-set-input-focus) #'ignore)
              ((symbol-function 'select-frame) #'ignore)
              ((symbol-function 'lispm-desktop-apps-windows) (lambda (_) (list app-win)))
              ((symbol-function 'lispm-desktop-platinum-hide-window)
               (lambda (f) (setf (alist-get f visibility) nil)))
              ((symbol-function 'lispm-desktop-platinum-show-window)
               (lambda (f) (setf (alist-get f visibility) t)))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () nil))
              ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-unlock-fullscreen)
               (lambda ()
                 (setq during-lock
                       (list :screen-visible (alist-get screen visibility)
                             :hidden-param (alist-get 'lispm-desktop-hidden
                                                      (alist-get screen params))
                             :tab-bar (alist-get 'tab-bar-lines
                                                 (alist-get screen params))
                             :app-visible (alist-get app-win visibility)
                             :strip-visible (alist-get strip-child visibility)
                             :scroll-visible (alist-get scroll-child visibility))
                       locked nil))))
      (lispm-desktop-auth--lock-screen)
      ;; During lock: screen unhidden, Coherence marker suspended, tab-bar 0, all children hidden.
      (should (equal during-lock
                     '(:screen-visible t :hidden-param nil :tab-bar 0
                       :app-visible nil :strip-visible nil :scroll-visible nil)))
      ;; After unlock: Coherence iconified state, tab-bar-lines, app window and children restored.
      (should (eq (alist-get screen visibility) 'icon))
      (should (equal (alist-get 'lispm-desktop-hidden (alist-get screen params))
                     '(:undecorated t)))
      (should (eql (alist-get 'tab-bar-lines (alist-get screen params)) 1))
      (should (eq (alist-get app-win visibility) t))
      (should (eq (alist-get strip-child visibility) t))
      (should (eq (alist-get scroll-child visibility) t)))))

(ert-deftest lispm-desktop-auth-test-fullscreen-lock-restores-dark-frame-colors ()
  "Full-screen lock on a visible graphic frame saves and restores dark-theme
`background-color', `foreground-color', and `fringe' when the page closes."
  (require 'lispm-auth)
  (lispm-desktop-auth-ensure)
  (save-window-excursion
    (let* ((noninteractive nil)
           (lispm-auth-page-windowed nil)
           (frame (selected-frame))
           (params (list (cons 'background-color "#282a36")
                         (cons 'foreground-color "#f8f8f2")))
           (fringe-bg "#282a36")
           (page (list :buffer nil :frame nil
                       :window-configuration nil
                       :frame-parameters nil
                       :password "" :first nil :stage 'single)))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'frame-visible-p) (lambda (&rest _) t))
                ((symbol-function 'frame-parent) (lambda (&rest _) nil))
                ((symbol-function 'frame-parameter)
                 (lambda (_f k) (alist-get k params)))
                ((symbol-function 'set-frame-parameter)
                 (lambda (_f k v) (setf (alist-get k params) v)))
                ((symbol-function 'face-background)
                 (lambda (&rest _) fringe-bg))
                ((symbol-function 'set-face-background)
                 (lambda (_face color &rest _) (setq fringe-bg color)))
                ((symbol-function 'set-face-attribute) #'ignore)
                ((symbol-function 'lispm-auth--page-redraw) #'ignore)
                ((symbol-function 'redisplay) #'ignore))
        (unwind-protect
            (progn
              (lispm-auth--page-show page)
              (should-not (equal (alist-get 'background-color params) "#282a36"))
              (lispm-auth--page-hide page)
              (should (equal (alist-get 'background-color params) "#282a36"))
              (should (equal (alist-get 'foreground-color params) "#f8f8f2"))
              (should (equal fringe-bg "#282a36")))
          (when-let* ((b (get-buffer " *LispM Password*")))
            (kill-buffer b)))))))

(ert-deftest lispm-desktop-auth-test-prompt-active-blocks-assistant-and-installer ()
  "Background package refreshes during startup unlock never displace
` *LispM Password*' with Setup Assistant or the early installer screen."
  (require 'lispm-desktop-assistant)
  (require 'lispm-desktop-installer-screen)
  (save-window-excursion
    (delete-other-windows)
    (let ((noninteractive nil)
          (lispm-desktop-setup--in-progress t)
          (lispm-desktop-assistant--setup-stage "Preparing password protection")
          (page-buf (get-buffer-create " *LispM Password*"))
          (refreshed nil))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) page-buf)
            (should (lispm-desktop-auth-prompt-active-p))
            (cl-letf (((symbol-function 'daemonp) (lambda () nil))
                      ((symbol-function 'terminal-name) (lambda (&rest _) "ns"))
                      ((symbol-function 'lispm-desktop-assistant--focus-mode-p) (lambda () nil))
                      ((symbol-function 'lispm-desktop-assistant-available-p) (lambda () t)))
              (lispm-desktop-assistant--package-operation
               (lambda (&rest _) (setq refreshed t) 'ok) t)
              (lispm-desktop-assistant-ensure-progress "Preparing password protection")
              (lispm-desktop-installer-screen-ensure "Refreshing software sources..."))
            (should refreshed)
            (should (eq (window-buffer (selected-window)) page-buf))
            (should-not (get-buffer lispm-desktop-assistant-buffer-name))
            (should-not lispm-desktop-installer-screen--active))
        (lispm-desktop-assistant-close)
        (lispm-desktop-installer-screen-stop)
        (when (buffer-live-p page-buf)
          (kill-buffer page-buf))))))

(ert-deftest lispm-desktop-auth-test-background-timers-defer-while-auth-or-setup-active ()
  "Software Update and App Store background timers defer while setup or
an Auth prompt is active, and run once unlocked."
  (require 'lispm-desktop-update)
  (cl-letf (((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
            ((symbol-function 'lispm-desktop-deps-ensure) #'ignore)
            ((symbol-function 'lispm-desktop-deps-ensure-auth) #'ignore))
    (require 'lispm-desktop-store)
    (require 'lispm-desktop))
  (let ((noninteractive nil)
        (lispm-desktop-update-check-automatically t)
        (lispm-desktop-update--checking nil)
        (lispm-desktop-update--checked nil)
        (lispm-desktop-auth--prompting t)
        (lispm-desktop-setup--in-progress nil)
        (checked 0)
        (store-ran 0)
        (scheduled nil)
        (idle-scheduled nil))
    (cl-letf (((symbol-function 'lispm-desktop-update-check)
               (lambda (&rest _) (setq checked (1+ checked))))
              ((symbol-function 'lispm-desktop-store--pending-defaults)
               (lambda () (setq store-ran (1+ store-ran)) nil))
              ((symbol-function 'run-at-time)
               (lambda (secs repeat fn &rest args)
                 (push (list secs repeat fn args) scheduled)
                 'mock-timer))
              ((symbol-function 'run-with-idle-timer)
               (lambda (secs repeat fn &rest args)
                 (push (list secs repeat fn args) idle-scheduled)
                 'mock-idle-timer)))
      (lispm-desktop-update--tick)
      (lispm-desktop-update--offer nil)
      (lispm-desktop-store--start-defaults)
      (should (= checked 0))
      (should (= store-ran 0))
      (should (= (length scheduled) 1))
      (should (= (length idle-scheduled) 2))
      (let ((lispm-desktop-auth--prompting nil))
        (lispm-desktop-update--tick)
        (lispm-desktop-store--start-defaults)
        (should (= checked 1))
        (should (= store-ran 1))))
    (let ((lispm-desktop-update--timer (run-at-time 3600 nil #'ignore)))
      (unwind-protect
          (progn
            (lispm-desktop--clear-startup-hooks)
            (should-not lispm-desktop-update--timer))
        (when (timerp lispm-desktop-update--timer)
          (cancel-timer lispm-desktop-update--timer))))))

(ert-deftest lispm-desktop-auth-test-will-prompt-p-gates-early-reveal ()
  "Return non-nil only when Auth will prompt interactively on a visible frame."
  (let ((lispm-desktop-auth-apps '(desktop)))
    (cl-letf (((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_app) t))
              ((symbol-function 'lispm-auth-locked-p) (lambda () t)))
      ;; Batch mode never prompts interactively.
      (let ((noninteractive t))
        (should-not (lispm-desktop-auth-will-prompt-p)))
      ;; Interactive, non-hidden, password required, and locked -> prompts.
      (let ((noninteractive nil))
        (should (lispm-desktop-auth-will-prompt-p))))
    ;; Unlocked store -> no prompt.
    (cl-letf (((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_app) t))
              ((symbol-function 'lispm-auth-locked-p) (lambda () nil)))
      (let ((noninteractive nil))
        (should-not (lispm-desktop-auth-will-prompt-p))))
    ;; App does not require a password -> no prompt.
    (cl-letf (((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () nil))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_app) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () t)))
      (let ((noninteractive nil))
        (should-not (lispm-desktop-auth-will-prompt-p))))
    ;; Started hidden -> no prompt on the desktop frame.
    (cl-letf (((symbol-function 'lispm-desktop-auth-started-hidden-p) (lambda () t))
              ((symbol-function 'lispm-auth-app-requires-password-p) (lambda (_app) t))
              ((symbol-function 'lispm-auth-locked-p) (lambda () t)))
      (let ((noninteractive nil))
        (should-not (lispm-desktop-auth-will-prompt-p))))))

(ert-deftest lispm-desktop-auth-test-reveal-for-auth-replaces-scratch-before-reveal ()
  "Replace `*scratch*' with the desktop background before revealing for Auth."
  (cl-letf (((symbol-function 'lispm-desktop-deps--requirements) #'ignore)
            ((symbol-function 'lispm-desktop-deps-ensure) #'ignore)
            ((symbol-function 'lispm-desktop-deps-ensure-auth) #'ignore))
    (require 'lispm-desktop))
  (let ((scratch (get-buffer-create "*scratch*"))
        (bg (generate-new-buffer " *Desktop Background Test*"))
        (buffer-at-reveal nil))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) scratch)
          (cl-letf (((symbol-function 'lispm-desktop-empty-buffer) (lambda () bg))
                    ((symbol-function 'lispm-desktop-early-reveal-frame)
                     (lambda ()
                       (setq buffer-at-reveal (window-buffer (selected-window))))))
            (lispm-desktop--reveal-for-auth)
            (should (eq buffer-at-reveal bg))
            (should (eq (window-buffer (selected-window)) bg))))
      (when (buffer-live-p bg)
        (kill-buffer bg)))))

(ert-deftest lispm-desktop-auth-test-blocks-emacsclient-while-locked ()
  "Reject `emacsclient' server requests while `lispm-desktop-auth--locking' is non-nil."
  (require 'server)
  (let ((orig-called 0)
        (sent nil)
        (deleted nil))
    (cl-letf (((symbol-function 'server-send-string)
               (lambda (_proc s) (push s sent)))
              ((symbol-function 'process-live-p)
               (lambda (_proc) t))
              ((symbol-function 'delete-process)
               (lambda (proc) (push proc deleted))))
      ;; While locked: reject with -error and close client process without calling orig.
      (let ((lispm-desktop-auth--locking t))
        (lispm-desktop-auth--guard-server-filter
         (lambda (_p _s) (setq orig-called (1+ orig-called)))
         'mock-client-proc
         "-eval (message \"pwned\")\n")
        (should (= orig-called 0))
        (should (= (length sent) 1))
        (should (string-prefix-p "-error " (car sent)))
        (should (equal deleted '(mock-client-proc))))
      ;; While unlocked: pass straight through to orig.
      (let ((lispm-desktop-auth--locking nil))
        (lispm-desktop-auth--guard-server-filter
         (lambda (_p _s) (setq orig-called (1+ orig-called)))
         'mock-client-proc
         "-eval (+ 1 2)\n")
        (should (= orig-called 1))))))

(ert-deftest lispm-desktop-auth-test-background-lock-does-not-steal-focus ()
  "Auto-locking while another OS app is focused must not raise or focus Emacs."
  (let* ((noninteractive nil)
         (screen 'desktop-screen)
         (focused-calls nil)
         (raised-calls nil)
         (bg-flag-during-lock nil)
         (locked t))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'selected-frame) (lambda () screen))
              ((symbol-function 'lispm-desktop-auth--screen) (lambda () screen))
              ((symbol-function 'framep) (lambda (f) (eq f screen)))
              ((symbol-function 'frame-live-p) (lambda (f) (eq f screen)))
              ((symbol-function 'frame-list) (lambda () (list screen)))
              ((symbol-function 'frame-parent) (lambda (_f) nil))
              ((symbol-function 'frame-visible-p) (lambda (_f) 'icon))
              ((symbol-function 'frame-focus-state) (lambda (_f) nil))
              ((symbol-function 'frame-parameter) (lambda (_f _k) nil))
              ((symbol-function 'set-frame-parameter) #'ignore)
              ((symbol-function 'make-frame-visible) #'ignore)
              ((symbol-function 'iconify-frame) #'ignore)
              ((symbol-function 'raise-frame)
               (lambda (f) (push f raised-calls)))
              ((symbol-function 'select-frame-set-input-focus)
               (lambda (f &rest _) (push f focused-calls)))
              ((symbol-function 'select-frame) #'ignore)
              ((symbol-function 'lispm-desktop-apps-windows) (lambda (_) nil))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () nil))
              ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-unlock-fullscreen)
               (lambda ()
                 (setq bg-flag-during-lock lispm-desktop-auth--background-lock
                       locked nil))))
      (lispm-desktop-auth--lock-screen)
      (should bg-flag-during-lock)
      (should (null raised-calls))
      (should (null focused-calls)))))

(ert-deftest lispm-desktop-auth-test-foreground-lock-focuses-screen ()
  "Locking while LispM holds OS focus raises and focuses the lock screen."
  (let* ((noninteractive nil)
         (screen 'desktop-screen)
         (focused-calls nil)
         (raised-calls nil)
         (bg-flag-during-lock 'unset)
         (locked t))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'selected-frame) (lambda () screen))
              ((symbol-function 'lispm-desktop-auth--screen) (lambda () screen))
              ((symbol-function 'framep) (lambda (f) (eq f screen)))
              ((symbol-function 'frame-live-p) (lambda (f) (eq f screen)))
              ((symbol-function 'frame-list) (lambda () (list screen)))
              ((symbol-function 'frame-parent) (lambda (_f) nil))
              ((symbol-function 'frame-visible-p) (lambda (_f) 'icon))
              ((symbol-function 'frame-focus-state) (lambda (_f) t))
              ((symbol-function 'frame-parameter) (lambda (_f _k) nil))
              ((symbol-function 'set-frame-parameter) #'ignore)
              ((symbol-function 'make-frame-visible) #'ignore)
              ((symbol-function 'iconify-frame) #'ignore)
              ((symbol-function 'raise-frame)
               (lambda (f) (push f raised-calls)))
              ((symbol-function 'select-frame-set-input-focus)
               (lambda (f &rest _) (push f focused-calls)))
              ((symbol-function 'select-frame) #'ignore)
              ((symbol-function 'lispm-desktop-apps-windows) (lambda (_) nil))
              ((symbol-function 'lispm-desktop-started-as-terminal-p) (lambda () nil))
              ((symbol-function 'lispm-terminal-p) (lambda (&rest _) nil))
              ((symbol-function 'lispm-auth-locked-p) (lambda () locked))
              ((symbol-function 'lispm-auth-unlock-fullscreen)
               (lambda ()
                 (setq bg-flag-during-lock lispm-desktop-auth--background-lock
                       locked nil))))
      (lispm-desktop-auth--lock-screen)
      (should-not bg-flag-during-lock)
      (should (equal raised-calls (list screen)))
      (should (memq screen focused-calls)))))

(provide 'lispm-desktop-auth-test-locking-and-focus)
;;; lispm-desktop-auth-test-locking-and-focus.el ends here
