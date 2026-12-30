;;; lispm-desktop-editor-splash.el --- Splash for Editor  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-editor.el.

;;; Code:

(require 'lispm-desktop-surface)
(require 'face-remap)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-ui-base)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-i18n)

(defvar lispm-desktop-sidebar-views)
(defvar lispm-desktop-editor--frame)
(defvar lispm-desktop-editor--last-workspace)
(defvar lispm-desktop-editor--closed)
(declare-function lispm-desktop-editor-floating-p "lispm-desktop-editor" ())
(declare-function lispm-desktop-editor--workspace-tab-p "lispm-desktop-editor" (tab))
(declare-function lispm-desktop-editor--in-workspace-p "lispm-desktop-editor" (&optional frame))
(defvar lispm-desktop-editor-strip-buffer-name)
(declare-function lispm-desktop-editor--delete-side-windows "lispm-desktop-editor" ())
(defvar lispm-desktop-editor--views)
(declare-function lispm-desktop-editor-close "lispm-desktop-editor" ())
(declare-function lispm-desktop-editor--document-p "lispm-desktop-editor" (buffer))
(declare-function lispm-desktop-editor--unshade "lispm-desktop-editor" ())
(declare-function lispm-desktop-sidebar--call "lispm-desktop-sidebar" (view what))
(declare-function treemacs-get-local-buffer "treemacs-scope" ())

;;;; Setup

(declare-function lispm-desktop-genera--welcome-input "lispm-desktop-genera"
                  (width &optional content-width inactive))
(declare-function lispm-desktop-genera--welcome-logo "lispm-desktop-genera" (win))
(declare-function lispm-desktop-genera-welcome-text "lispm-desktop-genera"
                  (width height &optional focused logo))
(declare-function lispm-desktop-genera-welcome-actions "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera--approval-token "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera--welcome-colors "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-command "lispm-desktop-genera" (input))
(declare-function lispm-desktop-genera-listener-self-insert "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-backspace "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-kill-input "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-abort "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-yank "lispm-desktop-genera" (&optional text))
(declare-function lispm-desktop-genera-listener-complete "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-ret "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-history-previous "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-listener-history-next "lispm-desktop-genera" ())
(declare-function lispm-desktop-genera-mouse-system-menu "lispm-desktop-genera" (event))
(declare-function lispm-desktop-genera-system-menu "lispm-desktop-genera" (&optional x y window))
(declare-function lispm-desktop-agent-lispm-new "lispm-desktop-lispm" (&optional role))
(declare-function lispm-desktop-guide "lispm-desktop-guide" ())
(declare-function lispm-terminal-quit "lispm-terminal" ())
(defvar lispm-desktop-genera--listener-input)
(defvar lispm-desktop-genera--listener-working-text)
(defvar lispm-desktop-genera--listener-output)
(defvar lispm-desktop-genera--listener-history-index)
(defvar evil-emacs-state-cursor)
(defvar evil-normal-state-cursor)

(defconst lispm-desktop-editor-splash-buffer-name "*GNU Emacs*"
  "Name of the buffer of the unified LispM × GNU Emacs welcome screen.")

(defvar-local lispm-desktop-editor--splash-focused nil
  "Key of the focused quick-action button on the welcome screen, or nil.")

(defvar-local lispm-desktop-editor--splash-label nil
  "Rendered label of the focused action, for use during redisplay.")

(defvar-local lispm-desktop-editor--splash-background nil
  "Face remapping cookies coloring the welcome screen buffer.")

(defvar-local lispm-desktop-editor--splash-state nil
  "Last welcome page layout and input, including IME preedit.")

(declare-function lispm-desktop-genera-run-action "lispm-desktop-genera" (key))

(defun lispm-desktop-editor--choose-action (key)
  "Focus the command prompt or dispatch the welcome action KEY."
  (let ((action (unless (eq key 'command) key)))
    (unless (eq action lispm-desktop-editor--splash-focused)
      (setq lispm-desktop-editor--splash-focused action)
      (lispm-desktop-editor--render-splash (selected-window)))
    (when action
      (run-at-time 0 nil #'lispm-desktop-genera-run-action action))))

(defun lispm-desktop-editor--splash-runnable-p ()
  "Return non-nil if the Listener has text left after trimming whitespace."
  (or (string-match-p "[^ \t\r\n]" (or (bound-and-true-p lispm-desktop-genera--listener-input) ""))
      (string-match-p "[^ \t\r\n]" (or (bound-and-true-p lispm-desktop-genera--listener-working-text) ""))))

(defun lispm-desktop-editor--splash-info ()
  "Describe Return without discovering available actions during redisplay."
  (concat "RET  "
          (cond
           ((lispm-desktop-editor--splash-runnable-p) (lispm-desktop-tr "Run command"))
           ((and lispm-desktop-editor--splash-focused lispm-desktop-editor--splash-label))
           ((bound-and-true-p lispm-desktop-genera--listener-ai-active)
            (lispm-desktop-tr "Refresh"))
           (t (lispm-desktop-tr "Show commands")))))

(defun lispm-desktop-editor-splash-click (event)
  "Activate the welcome screen action under mouse EVENT."
  (interactive "e")
  (when-let* ((pos (event-start event))
              (win (posn-window pos))
              ((window-live-p win))
              (pt (posn-point pos))
              ((integer-or-marker-p pt)))
    (select-window win)
    (lispm-desktop-editor--choose-action
     (and (<= (point-min) pt (point-max))
          (get-text-property pt 'lispm-desktop-welcome-action)))))

(defun lispm-desktop-editor-splash--input-active-p ()
  "Return non-nil when `Command: █' on the welcome screen holds live text."
  (or (not (string-empty-p (or (bound-and-true-p lispm-desktop-genera--listener-input) "")))
      (not (string-empty-p (or (bound-and-true-p lispm-desktop-genera--listener-working-text) "")))))

(defun lispm-desktop-editor--splash-step (delta)
  "Move welcome screen button focus by DELTA (1 or -1)."
  (let* ((keys (mapcar #'car (lispm-desktop-genera-welcome-actions)))
         (idx (seq-position keys lispm-desktop-editor--splash-focused)))
    (when keys
      (setq lispm-desktop-editor--splash-focused
            (nth (lispm-ui-modal-cycle idx delta (length keys)) keys))
      (lispm-desktop-editor--render-splash nil t))))

(defun lispm-desktop-editor-splash-next ()
  "Focus the next quick-action button on the welcome screen."
  (interactive)
  (lispm-desktop-editor--splash-step 1))

(defun lispm-desktop-editor-splash-previous ()
  "Focus the previous quick-action button on the welcome screen."
  (interactive)
  (lispm-desktop-editor--splash-step -1))

(defun lispm-desktop-editor-splash-right ()
  "Focus the next button when `Command: █' is empty."
  (interactive)
  (if (lispm-desktop-editor-splash--input-active-p)
      (when lispm-desktop-editor--splash-focused
        (setq lispm-desktop-editor--splash-focused nil)
        (lispm-desktop-editor--render-splash nil t))
    (lispm-desktop-editor-splash-next)))

(defun lispm-desktop-editor-splash-left ()
  "Focus the previous button when `Command: █' is empty."
  (interactive)
  (if (lispm-desktop-editor-splash--input-active-p)
      (when lispm-desktop-editor--splash-focused
        (setq lispm-desktop-editor--splash-focused nil)
        (lispm-desktop-editor--render-splash nil t))
    (lispm-desktop-editor-splash-previous)))

(defun lispm-desktop-editor-splash-up ()
  "Cycle previous Listener history while typing, or focus the previous button."
  (interactive)
  (if (or (lispm-desktop-editor-splash--input-active-p)
          (bound-and-true-p lispm-desktop-genera--listener-history-index))
      (progn
        (setq lispm-desktop-editor--splash-focused nil)
        (when (fboundp 'lispm-desktop-genera-listener-history-previous)
          (call-interactively #'lispm-desktop-genera-listener-history-previous)))
    (lispm-desktop-editor-splash-previous)))

(defun lispm-desktop-editor-splash-down ()
  "Cycle next Listener history while typing, or focus the next button."
  (interactive)
  (if (or (lispm-desktop-editor-splash--input-active-p)
          (bound-and-true-p lispm-desktop-genera--listener-history-index))
      (progn
        (setq lispm-desktop-editor--splash-focused nil)
        (when (fboundp 'lispm-desktop-genera-listener-history-next)
          (call-interactively #'lispm-desktop-genera-listener-history-next)))
    (lispm-desktop-editor-splash-next)))

(defun lispm-desktop-editor-splash-tab ()
  "Complete Listener input when non-empty, else focus the next button."
  (interactive)
  (if (and (lispm-desktop-editor-splash--input-active-p)
           (fboundp 'lispm-desktop-genera-listener-complete))
      (call-interactively #'lispm-desktop-genera-listener-complete)
    (lispm-desktop-editor-splash-next)))

(defun lispm-desktop-editor-splash-self-insert ()
  "Type the pressed character into `Command: █' on the welcome screen."
  (interactive)
  (setq lispm-desktop-editor--splash-focused nil)
  (when (fboundp 'lispm-desktop-genera-listener-self-insert)
    (call-interactively #'lispm-desktop-genera-listener-self-insert)))

(defun lispm-desktop-editor-splash-yank (&optional text)
  "Paste TEXT (or the top of the kill ring) into `Command: █'."
  (interactive)
  (setq lispm-desktop-editor--splash-focused nil)
  (when (fboundp 'lispm-desktop-genera-listener-yank)
    (lispm-desktop-genera-listener-yank text)))

(defun lispm-desktop-editor--splash-live-focus ()
  "Discard focus on an action that is no longer available."
  (when lispm-desktop-editor--splash-focused
    (unless (assq lispm-desktop-editor--splash-focused
                  (lispm-desktop-genera-welcome-actions))
      (setq lispm-desktop-editor--splash-focused nil))
    lispm-desktop-editor--splash-focused))

(defun lispm-desktop-editor-splash-spc ()
  "Insert a space into `Command: █', or activate the focused button."
  (interactive)
  (if (and (lispm-desktop-editor--splash-live-focus)
           (not (lispm-desktop-editor-splash--input-active-p)))
      (lispm-desktop-genera-run-action lispm-desktop-editor--splash-focused)
    (lispm-desktop-editor-splash-self-insert)))

(defun lispm-desktop-editor-splash-ret ()
  "Execute the live `Command: █' input, or activate the focused button."
  (interactive)
  (cond
   ((and (lispm-desktop-editor--splash-runnable-p)
         (fboundp 'lispm-desktop-genera-listener-ret))
    (setq lispm-desktop-editor--splash-focused nil)
    (call-interactively #'lispm-desktop-genera-listener-ret))
   ((lispm-desktop-editor--splash-live-focus)
    (lispm-desktop-genera-run-action lispm-desktop-editor--splash-focused))
   ((fboundp 'lispm-desktop-genera-listener-ret)
    (call-interactively #'lispm-desktop-genera-listener-ret))
   (t
    (call-interactively #'lispm-desktop-genera-command))))

(defun lispm-desktop-editor-splash-abort ()
  "Clear button focus and abort any live input at `Command: █'."
  (interactive)
  (setq lispm-desktop-editor--splash-focused nil)
  (if (fboundp 'lispm-desktop-genera-listener-abort)
      (call-interactively #'lispm-desktop-genera-listener-abort)
    (lispm-desktop-editor--render-splash nil t)))

(defun lispm-desktop-editor-splash-focus-mode ()
  "Toggle Focus Mode from the unified welcome screen."
  (interactive)
  (if (bound-and-true-p lispm-terminal-mode)
      (when (fboundp 'lispm-terminal-quit)
        (call-interactively #'lispm-terminal-quit))
    (call-interactively #'lispm-desktop-apps-focus-mode)))

(defvar lispm-desktop-editor-splash-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (keymap-set map "<remap> <self-insert-command>" #'lispm-desktop-editor-splash-self-insert)
    (cl-loop for ch from 33 to 126 do
             (define-key map (vector ch) #'lispm-desktop-editor-splash-self-insert))
    (keymap-set map "SPC" #'lispm-desktop-editor-splash-spc)
    (keymap-set map "DEL" #'lispm-desktop-genera-listener-backspace)
    (keymap-set map "<backspace>" #'lispm-desktop-genera-listener-backspace)
    (keymap-set map "C-u" #'lispm-desktop-genera-listener-kill-input)
    (keymap-set map "C-k" #'lispm-desktop-genera-listener-kill-input)
    (keymap-set map "C-y" #'lispm-desktop-editor-splash-yank)
    (keymap-set map "M-v" #'lispm-desktop-editor-splash-yank)
    (keymap-set map "s-v" #'lispm-desktop-editor-splash-yank)
    (keymap-set map "M-p" #'lispm-desktop-genera-listener-history-previous)
    (keymap-set map "M-n" #'lispm-desktop-genera-listener-history-next)
    (keymap-set map "C-g" #'lispm-desktop-editor-splash-abort)
    (keymap-set map "<escape>" #'lispm-desktop-editor-splash-abort)
    (keymap-set map "<down-mouse-1>" #'ignore)
    (keymap-set map "<mouse-1>" #'lispm-desktop-editor-splash-click)
    (keymap-set map "<down-mouse-3>" #'lispm-desktop-genera-mouse-system-menu)
    (keymap-set map "<mouse-3>" #'ignore)
    (keymap-set map "TAB" #'lispm-desktop-editor-splash-tab)
    (keymap-set map "<tab>" #'lispm-desktop-editor-splash-tab)
    (keymap-set map "<right>" #'lispm-desktop-editor-splash-right)
    (keymap-set map "<down>" #'lispm-desktop-editor-splash-down)
    (keymap-set map "C-f" #'lispm-desktop-editor-splash-right)
    (keymap-set map "C-n" #'lispm-desktop-editor-splash-down)
    (keymap-set map "<backtab>" #'lispm-desktop-editor-splash-previous)
    (keymap-set map "S-TAB" #'lispm-desktop-editor-splash-previous)
    (keymap-set map "<left>" #'lispm-desktop-editor-splash-left)
    (keymap-set map "<up>" #'lispm-desktop-editor-splash-up)
    (keymap-set map "C-b" #'lispm-desktop-editor-splash-left)
    (keymap-set map "C-p" #'lispm-desktop-editor-splash-up)
    (keymap-set map "RET" #'lispm-desktop-editor-splash-ret)
    (keymap-set map "<return>" #'lispm-desktop-editor-splash-ret)
    map)
  "Keymap of the unified LispM Desktop welcome screen.")

(defun lispm-desktop-editor--paint-splash (buffer)
  "Color BUFFER and its fringes with the welcome screen's background."
  (when (and (buffer-live-p buffer)
             (fboundp 'lispm-desktop-genera--welcome-colors))
    (with-current-buffer buffer
      (let ((bg (car (lispm-desktop-genera--welcome-colors))))
        (mapc #'face-remap-remove-relative lispm-desktop-editor--splash-background)
        (setq lispm-desktop-editor--splash-background
              (list (face-remap-add-relative 'default :background bg)
                    (face-remap-add-relative 'fringe :background bg)))))))

(defun lispm-desktop-editor--draw-welcome (win layout input force)
  "Show LAYOUT and INPUT in WIN, rebuilding the page on FORCE or reflow."
  (let* ((inhibit-read-only t)
         (width (car layout))
         (height (cadr layout))
         (state (cons layout input))
         (reflow (or force (not (equal layout (car lispm-desktop-editor--splash-state)))
                     (zerop (buffer-size)))))
    (when (or reflow (not (equal state lispm-desktop-editor--splash-state)))
      (if reflow
          (progn
            (erase-buffer)
            (insert (lispm-desktop-genera-welcome-text
                     width height lispm-desktop-editor--splash-focused
                     (lispm-desktop-genera--welcome-logo win))))
        ;; Leave the logo, button properties and multi-line output untouched.
        (goto-char (text-property-any (point-min) (point-max)
                                      'lispm-desktop-welcome-cursor t))
        (delete-region (line-beginning-position) (line-end-position))
        (insert (lispm-desktop-genera--welcome-input
                 width nil lispm-desktop-editor--splash-focused)))
      (setq lispm-desktop-editor--splash-state state)
      ;; In a very short split, scroll the newly focused button into view.
      (goto-char (or (and lispm-desktop-editor--splash-focused
                          (text-property-any (point-min) (point-max)
                                             'lispm-desktop-welcome-action
                                             lispm-desktop-editor--splash-focused))
                     (text-property-any (point-min) (point-max)
                                        'lispm-desktop-welcome-cursor t)))
      (setq lispm-desktop-editor--splash-label (get-text-property (point) 'lispm-ui-label))
      (when (eq (window-buffer win) (current-buffer))
        (when reflow
          (set-window-start win (point-min) t)
          (set-window-hscroll win 0))
        (set-window-point win (point))))))

(defun lispm-desktop-editor--render-splash (&optional window force)
  "Fit the native welcome page to WINDOW, optionally forcing a full reflow."
  (when-let* ((buffer (get-buffer lispm-desktop-editor-splash-buffer-name))
              ((fboundp 'lispm-desktop-genera-welcome-text)))
    (let ((win (or (and (window-live-p window)
                        (eq (window-buffer window) buffer)
                        window)
                   (get-buffer-window buffer t)
                   (selected-window))))
      (with-current-buffer buffer
        (when (derived-mode-p 'lispm-desktop-editor-splash-mode)
          ;; Composition, completion and history can also start input.
          (when (lispm-desktop-editor-splash--input-active-p)
            (setq lispm-desktop-editor--splash-focused nil))
          (lispm-desktop-editor--splash-live-focus)
          (lispm-desktop-editor--draw-welcome
           win (list (window-body-width win) (window-body-height win)
                     lispm-desktop-editor--splash-focused
                     lispm-desktop-look lispm-desktop-theme
                     (display-images-p (window-frame win))
                     (bound-and-true-p lispm-terminal-mode)
                     lispm-desktop-genera--listener-output
                     (lispm-desktop-genera--approval-token))
           (cons lispm-desktop-genera--listener-input
                 lispm-desktop-genera--listener-working-text)
           force))))))

(defun lispm-desktop-editor--refresh-splash (&rest _)
  "Re-render the welcome screen when the look, theme or language changes."
  (when-let* ((buffer (get-buffer lispm-desktop-editor-splash-buffer-name)))
    (lispm-desktop-editor--paint-splash buffer)
    (lispm-desktop-editor--render-splash nil t)))

(defun lispm-desktop-editor--splash-scroll-bar (buffer)
  "Disable scroll bars on the welcome screen BUFFER."
  (and (eq (buffer-local-value 'major-mode buffer)
           'lispm-desktop-editor-splash-mode)
       'no))

(define-derived-mode lispm-desktop-editor-splash-mode special-mode "LispM"
  "Major mode of the unified LispM × GNU Emacs welcome screen.
\\{lispm-desktop-editor-splash-mode-map}"
  (visual-line-mode -1)
  (setq-local header-line-format nil
              cursor-type nil
              truncate-lines t
              auto-hscroll-mode nil
              scroll-margin 0
              scroll-conservatively 101
              auto-window-vscroll nil
              line-spacing 0
              left-fringe-width 1
              right-fringe-width 1
              show-trailing-whitespace nil
              evil-emacs-state-cursor '(nil)
              evil-normal-state-cursor '(nil)
              lispm-desktop-platinum-info #'lispm-desktop-editor--splash-info
              lispm-desktop-paste-function #'lispm-desktop-editor-splash-yank
              lispm-desktop-context-menu-function #'lispm-desktop-genera-system-menu
              revert-buffer-function (lambda (&rest _) (lispm-desktop-editor--refresh-splash)))
  (when (fboundp 'display-line-numbers-mode)
    (display-line-numbers-mode -1))
  (lispm-desktop-editor--paint-splash (current-buffer))
  (add-hook 'window-size-change-functions #'lispm-desktop-editor--render-splash nil t)
  (add-hook 'window-buffer-change-functions #'lispm-desktop-editor--render-splash nil t))

(defun lispm-desktop-editor-splash-buffer ()
  "Return the buffer of the unified LispM × GNU Emacs welcome screen,
made when missing without being shown."
  (let ((buffer (get-buffer-create lispm-desktop-editor-splash-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'lispm-desktop-editor-splash-mode)
        (lispm-desktop-editor-splash-mode)
        (lispm-desktop-editor--render-splash)))
    buffer))

(defun lispm-desktop-editor--new-workspace-buffer ()
  "Show the unified welcome screen in a new workspace's window; return nil.
This is the editor's `tab-bar-new-tab-choice'; the screen is put in the
window itself, see `lispm-desktop-show-in-new-tab'."
  (lispm-desktop-show-in-new-tab (lispm-desktop-editor-splash-buffer)))

(defun lispm-desktop-editor--show-splash (window)
  "Show the unified welcome screen in WINDOW when it is in an editor workspace
holding nothing else, and return non-nil; else return nil.
This is the editor's `lispm-desktop-empty-function'."
  (when (lispm-desktop-editor--in-workspace-p (window-frame window))
    (let ((buffer (lispm-desktop-editor-splash-buffer)))
      (set-window-buffer window buffer)
      (lispm-desktop-editor--render-splash window)
      (set-window-start window 1)
      t)))

(defun lispm-desktop-editor-kill ()
  "Kill the floating editor and reset its workspace, sidebar and geometry state.
Unlike `lispm-desktop-editor-close', which buries the editor frame while
preserving its buffers, sidebar view, workspace and geometry, this destroys
the floating frame and leaves no residual editor state behind."
  (interactive)
  (let* ((frame (and (lispm-desktop-editor-floating-p) lispm-desktop-editor--frame))
         (screen (lispm-desktop-apps-screen))
         (splash lispm-desktop-editor-splash-buffer-name)
         (keep (list lispm-desktop-buffer-name
                     lispm-desktop-empty-buffer-name
                     splash
                     "*scratch*"
                     "*Messages*"))
         (buffers
          (seq-uniq
           (seq-filter
            (lambda (buf)
              (and (buffer-live-p buf)
                   (not (member (buffer-name buf) keep))
                   (lispm-desktop-editor--document-p buf)))
            (append
             (when (frame-live-p frame)
               (append (mapcar #'window-buffer (window-list frame 'no-mini))
                       (frame-parameter frame 'buffer-list)
                       (frame-parameter frame 'buried-buffer-list)))
             (when (and (frame-live-p screen)
                        (lispm-desktop-editor--in-workspace-p screen))
               (mapcar #'window-buffer (window-list screen 'no-mini))))))))
    (when (cl-every #'lispm-desktop-platinum-confirm-close buffers)
      (when (frame-live-p frame)
        (lispm-desktop-editor--unshade)
        (with-selected-frame frame
          (dolist (entry lispm-desktop-sidebar-views)
            (when (and (fboundp 'lispm-desktop-sidebar--call)
                       (lispm-desktop-sidebar--call (car entry) :visible))
              (lispm-desktop-sidebar--call (car entry) :hide)))
          (lispm-desktop-editor--delete-side-windows)
          (when (fboundp 'treemacs-get-local-buffer)
            (when-let* ((tree (treemacs-get-local-buffer)))
              (kill-buffer tree)))))
      (setq lispm-desktop-editor--closed t
            lispm-desktop-editor--views nil
            lispm-desktop-editor--last-workspace nil)
      (when (frame-live-p screen)
        (with-selected-frame screen
          (lispm-desktop--select-tab screen)
          (let ((tabs (funcall tab-bar-tabs-function screen)))
            (tab-bar-tabs-set
             (seq-remove #'lispm-desktop-editor--workspace-tab-p tabs)
             screen))))
      (let ((next (and (frame-live-p frame)
                       (lispm-desktop-apps-focus-after frame))))
        (when (frame-live-p frame)
          (lispm-desktop-app-window-release frame)
          (setq lispm-desktop-editor--frame nil)
          (delete-frame frame))
        (setq lispm-desktop-app-window--geometry
              (assq-delete-all 'editor lispm-desktop-app-window--geometry))
        (let ((kill-buffer-query-functions nil))
          (dolist (buf buffers)
            (when (buffer-live-p buf)
              (kill-buffer buf)))
          (dolist (entry lispm-desktop-sidebar-views)
            (when-let* ((name (plist-get (cdr entry) :buffer))
                        (sbuf (get-buffer name)))
              (kill-buffer sbuf)))
          (when-let* ((strip (get-buffer lispm-desktop-editor-strip-buffer-name)))
            (kill-buffer strip)))
        (when-let* ((sbuf (get-buffer splash)))
          (with-current-buffer sbuf
            (setq lispm-desktop-editor--splash-focused nil
                  lispm-desktop-editor--splash-state nil)))
        (unless (or next (lispm-desktop-apps-hidden-p))
          (lispm-desktop-activate))))))

(provide 'lispm-desktop-editor-splash)
;;; lispm-desktop-editor-splash.el ends here
