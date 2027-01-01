;;; lispm-desktop-workspace.el --- First-class main-area workspaces -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; First-class, frame-independent Editor workspaces.
;;
;; Ownership invariants:
;;   - Editor host owns chrome windows (top strip, left sidebar).
;;   - Each `lispm-desktop-workspace' owns only its main-area layout,
;;     buffer membership, project root, and preferred sidebar view.
;;   - Switching workspaces only reconciles the main-area subtree via an
;;     explicit live non-side `main-leaf'; chrome windows are never
;;     destroyed, re-created, or used as `window-state-put' roots.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-platinum)

(defvar lispm-desktop-workspace-default-name "Home"
  "Display name of the built-in default Editor workspace.")

(defvar lispm-desktop-workspace-shared-buffers '("*scratch*" "*Messages*")
  "Buffer names visible in every workspace's buffer list.")

(defvar lispm-desktop-workspace-shell-names nil
  "Non-Editor shell surface tab names (e.g. Desktop or fullscreen Browser).")

(defvar lispm-desktop-workspace-after-switch-functions nil
  "Hook run with `(FROM TO)' after switching active Editor workspaces.")

;;; Invariant: `layout' is a `window-state-get' of the main subtree only;
;;; it never contains side windows or chrome buffers.
(cl-defstruct (lispm-desktop-workspace
               (:constructor lispm-desktop-workspace--make))
  "First-class Editor workspace independent of any Emacs frame or tab."
  id
  name
  project-root
  member-buffers
  layout
  primary-buffer
  view)

(defvar lispm-desktop-workspace--registry nil
  "Ordered list of `lispm-desktop-workspace' instances.")

(defvar lispm-desktop-workspace--active nil
  "Currently active `lispm-desktop-workspace' instance.")

(defvar lispm-desktop-workspace--next-id 0
  "Monotonic counter for workspace identity tokens.")

(defvar lispm-desktop-workspace--switching nil
  "Non-nil while reconciling a workspace switch.")

(defun lispm-desktop-workspace--normalize-root (directory)
  "Return canonical directory path for DIRECTORY without trailing slash, or nil."
  (when (and (stringp directory) (not (string-empty-p directory)))
    (directory-file-name (expand-file-name directory))))

(defun lispm-desktop-workspace--new-id ()
  "Return a fresh unique workspace identity token."
  (cl-incf lispm-desktop-workspace--next-id)
  (intern (format "ws-%d" lispm-desktop-workspace--next-id)))

(defun lispm-desktop-workspace--ensure-default ()
  "Ensure the default workspace exists in the registry and return it."
  (or (cl-find lispm-desktop-workspace-default-name
               lispm-desktop-workspace--registry
               :key #'lispm-desktop-workspace-name
               :test #'equal)
      (let ((ws (lispm-desktop-workspace--make
                 :id (lispm-desktop-workspace--new-id)
                 :name lispm-desktop-workspace-default-name)))
        (setq lispm-desktop-workspace--registry
              (cons ws lispm-desktop-workspace--registry))
        ws)))

(defun lispm-desktop-workspace-current ()
  "Return the active `lispm-desktop-workspace', initializing default if needed."
  (or (and (lispm-desktop-workspace-p lispm-desktop-workspace--active)
           (memq lispm-desktop-workspace--active lispm-desktop-workspace--registry)
           lispm-desktop-workspace--active)
      (setq lispm-desktop-workspace--active
            (lispm-desktop-workspace--ensure-default))))

(defun lispm-desktop-workspace-current-name ()
  "Return the name of the active Editor workspace."
  (lispm-desktop-workspace-name (lispm-desktop-workspace-current)))

(defun lispm-desktop-workspace-names ()
  "Return the ordered list of Editor workspace names."
  (lispm-desktop-workspace--ensure-default)
  (mapcar #'lispm-desktop-workspace-name lispm-desktop-workspace--registry))

(defun lispm-desktop-workspace-find (name &optional directory)
  "Find an existing workspace by DIRECTORY project root or NAME.
When DIRECTORY is given, never match a workspace bound to a different
project root."
  (let ((root (lispm-desktop-workspace--normalize-root directory)))
    (if root
        (or (cl-find root lispm-desktop-workspace--registry
                     :key #'lispm-desktop-workspace-project-root
                     :test #'equal)
            (cl-find-if (lambda (ws)
                          (and (null (lispm-desktop-workspace-project-root ws))
                               (equal (lispm-desktop-workspace-name ws) name)))
                        lispm-desktop-workspace--registry))
      (cl-find name lispm-desktop-workspace--registry
               :key #'lispm-desktop-workspace-name
               :test #'equal))))

(defun lispm-desktop-workspace--unique-name (name root)
  "Return a unique display name for NAME and normalized project ROOT."
  (let* ((base (if (and (stringp name) (not (string-empty-p name)))
                   name
                 (or root lispm-desktop-workspace-default-name)))
         (conflict (cl-find base lispm-desktop-workspace--registry
                            :key #'lispm-desktop-workspace-name
                            :test #'equal)))
    (if (not conflict)
        base
      (let* ((parent (and root
                          (file-name-nondirectory
                           (directory-file-name (file-name-directory root)))))
             (qualified (if (and parent (not (string-empty-p parent)))
                            (format "%s/%s" parent base)
                          base)))
        (if (not (cl-find qualified lispm-desktop-workspace--registry
                          :key #'lispm-desktop-workspace-name
                          :test #'equal))
            qualified
          (let ((n 2) (candidate nil))
            (while (progn
                     (setq candidate (format "%s<%d>" qualified n))
                     (cl-find candidate lispm-desktop-workspace--registry
                              :key #'lispm-desktop-workspace-name
                              :test #'equal))
              (setq n (1+ n)))
            candidate))))))

(defun lispm-desktop-workspace-ensure (name &optional directory)
  "Return `(WORKSPACE . FRESH-P)' for NAME and optional DIRECTORY."
  (lispm-desktop-workspace--ensure-default)
  (let ((root (lispm-desktop-workspace--normalize-root directory)))
    (if-let* ((existing (lispm-desktop-workspace-find name directory)))
        (progn
          (when (and root (null (lispm-desktop-workspace-project-root existing)))
            (setf (lispm-desktop-workspace-project-root existing) root))
          (cons existing nil))
      (let* ((unique (lispm-desktop-workspace--unique-name name root))
             (ws (lispm-desktop-workspace--make
                  :id (lispm-desktop-workspace--new-id)
                  :name unique
                  :project-root root)))
        (setq lispm-desktop-workspace--registry
              (append lispm-desktop-workspace--registry (list ws)))
        (cons ws t)))))

(defun lispm-desktop-workspace--member-buffer-p (buffer)
  "Return non-nil when BUFFER is eligible for workspace membership."
  (and (buffer-live-p buffer)
       (let ((name (buffer-name buffer)))
         (and (not (string-prefix-p " " name))
              (not (member name '("*Agents*" "*Shells*" "*Completions*")))))))

(defun lispm-desktop-workspace-add-buffer (buffer &optional ws)
  "Record BUFFER as a member of workspace WS (defaulting to current)."
  (when (lispm-desktop-workspace--member-buffer-p buffer)
    (let ((target (or ws (lispm-desktop-workspace-current))))
      (setf (lispm-desktop-workspace-member-buffers target)
            (cons buffer (delq buffer (seq-filter #'buffer-live-p
                                                  (lispm-desktop-workspace-member-buffers target))))))))

(defun lispm-desktop-workspace-buffers (&optional ws)
  "Return live member buffers of WS plus shared buffers."
  (let* ((target (or ws (lispm-desktop-workspace-current)))
         (members (seq-filter #'buffer-live-p (lispm-desktop-workspace-member-buffers target)))
         (shared (delq nil (mapcar #'get-buffer lispm-desktop-workspace-shared-buffers))))
    (setf (lispm-desktop-workspace-member-buffers target) members)
    (seq-uniq (append members shared))))

(defun lispm-desktop-workspace-buffer-p (buffer &optional ws)
  "Return non-nil when BUFFER belongs to WS or the shared buffer set."
  (and (buffer-live-p buffer)
       (or (member (buffer-name buffer) lispm-desktop-workspace-shared-buffers)
           (memq buffer (lispm-desktop-workspace-buffers ws)))))

(defun lispm-desktop-workspace--main-windows (&optional frame)
  "Return live non-side main-area windows of FRAME."
  (lispm-desktop-platinum-main-windows frame))

(defun lispm-desktop-workspace--valid-main-root-p (win)
  "Return non-nil when WIN is a valid non-side main subtree root."
  (and win
       (not (window-parameter win 'window-side))
       (not (window-parameter win 'lispm-desktop-chrome))))

(defun lispm-desktop-workspace-capture-main-state (frame primary)
  "Return a `window-state-get' of FRAME's main subtree with PRIMARY focused.
Returns nil if FRAME's main root is invalid or carries `window-side'."
  (let ((main (window-main-window frame)))
    (when (and (window-live-p primary)
               (lispm-desktop-workspace--valid-main-root-p main))
      (with-selected-window primary
        (let ((window-persistent-parameters '((window-atom . t))))
          (window-state-get main))))))

(defun lispm-desktop-workspace-restore-main-state (state window &optional preserve-focus)
  "Restore main-area STATE into explicit live non-side leaf WINDOW.
When PRESERVE-FOCUS is non-nil, restores the prior selected window.
Returns non-nil on success, or nil if restoration failed."
  (when (and state (window-live-p window)
             (not (window-parameter window 'window-side)))
    (let ((before (current-window-configuration)))
      (condition-case nil
          (progn
            (if preserve-focus
                (save-selected-window
                  (window-state-put state window 'safe))
              (window-state-put state window 'safe))
            t)
        (error
         (set-window-configuration before)
         nil)))))

;;; Post: result never contains side windows or chrome buffers.
(defun lispm-desktop-workspace-snapshot (&optional ws frame)
  "Capture FRAME's main-area layout and buffers into workspace WS."
  (let* ((target (or ws (lispm-desktop-workspace-current)))
         (frame (or frame (selected-frame))))
    (when (frame-live-p frame)
      (with-selected-frame frame
        (let ((main (window-main-window frame))
              (panes (lispm-desktop-workspace--main-windows frame)))
          (when (and panes (lispm-desktop-workspace--valid-main-root-p main))
            (let* ((primary (if (memq (selected-window) panes)
                                (selected-window)
                              (car (sort (copy-sequence panes)
                                         (lambda (a b)
                                           (> (window-use-time a) (window-use-time b)))))))
                   (state (lispm-desktop-workspace-capture-main-state frame primary)))
              (setf (lispm-desktop-workspace-layout target) state
                    (lispm-desktop-workspace-primary-buffer target) (window-buffer primary)
                    (lispm-desktop-workspace-view target)
                    (when (fboundp 'lispm-desktop-sidebar-current-view)
                      (lispm-desktop-sidebar-current-view)))
              (dolist (pane panes)
                (lispm-desktop-workspace-add-buffer (window-buffer pane) target)))))))
    target))

(defun lispm-desktop-workspace--recover-main-leaf (frame)
  "Recover a clean non-side main leaf on FRAME when no main window exists."
  (with-selected-frame frame
    (let ((win (frame-first-window frame))
          (ignore-window-parameters t))
      (walk-window-tree
       (lambda (w)
         (set-window-parameter w 'window-side nil)
         (set-window-parameter w 'window-slot nil))
       frame t 'nomini)
      (delete-other-windows win)
      (dolist (param '(window-side window-slot no-delete-other-windows
                       no-other-window window-atom lispm-desktop-chrome))
        (set-window-parameter win param nil))
      (set-window-dedicated-p win nil)
      win)))

;;; Post: (and (window-live-p result)
;;;            (not (window-parameter result 'window-side))
;;;            (eq result (window-main-window frame)))
(defun lispm-desktop-workspace--converge-main-leaf (&optional frame)
  "Reduce FRAME's main area to a single live non-side leaf window.
Side windows and chrome windows are never touched.  If FRAME has lost all
main windows, recovers a clean non-side leaf."
  (let* ((frame (or frame (selected-frame)))
         (panes (lispm-desktop-workspace--main-windows frame)))
    (if (null panes)
        (lispm-desktop-workspace--recover-main-leaf frame)
      (let ((keep (car panes)))
        (dolist (extra (cdr panes))
          (when (window-live-p extra)
            (let ((ignore-window-parameters t))
              (delete-window extra))))
        (set-window-dedicated-p keep nil)
        keep))))

(defun lispm-desktop-workspace--fallback-buffer (ws)
  "Choose a live buffer to show when WS has no restorable layout."
  (or (and (buffer-live-p (lispm-desktop-workspace-primary-buffer ws))
           (lispm-desktop-workspace-primary-buffer ws))
      (seq-find #'buffer-live-p (lispm-desktop-workspace-member-buffers ws))
      (get-buffer-create "*scratch*")))

(defun lispm-desktop-workspace--restore-main (ws &optional frame)
  "Restore WS's main-area layout into FRAME without touching chrome windows.
Preserves focus when the selected window is a side window; otherwise lets
`window-state-put' select the workspace's saved primary pane."
  (let ((frame (or frame (selected-frame))))
    (with-selected-frame frame
      (let* ((keep-side-focus (and (window-parameter (selected-window) 'window-side) t))
             (main-leaf (lispm-desktop-workspace--converge-main-leaf frame))
             (layout (lispm-desktop-workspace-layout ws))
             (restored (and layout
                            (lispm-desktop-workspace-restore-main-state
                             layout main-leaf keep-side-focus))))
        (unless restored
          (let ((leaf (if (window-live-p main-leaf)
                          main-leaf
                        (car (lispm-desktop-workspace--main-windows frame)))))
            (when (window-live-p leaf)
              (set-window-dedicated-p leaf nil)
              (set-window-buffer leaf (lispm-desktop-workspace--fallback-buffer ws)))))
        (car (lispm-desktop-workspace--main-windows frame))))))

(defun lispm-desktop-workspace-mount (&optional frame)
  "Mount the active workspace's main area onto Editor host FRAME.
Used during floating/fullscreen host transitions without moving inactive
workspaces."
  (let ((frame (or frame (selected-frame)))
        (ws (lispm-desktop-workspace-current)))
    (when (frame-live-p frame)
      (with-selected-frame frame
        (let ((lispm-desktop-workspace--switching t))
          (lispm-desktop-workspace--restore-main ws frame)
          (lispm-desktop-workspace--apply-buffer-predicate frame ws))))
    ws))

(defun lispm-desktop-workspace-import-tabs (&optional frame)
  "Import any legacy non-shell `tab-bar' tabs on FRAME into the registry once."
  (when (and (boundp 'tab-bar-tabs-function) (functionp tab-bar-tabs-function))
    (let ((shell-names (cons (bound-and-true-p lispm-desktop-tab-name)
                             lispm-desktop-workspace-shell-names)))
      (dolist (tab (funcall tab-bar-tabs-function frame))
        (let ((name (alist-get 'name tab)))
          (when (and (stringp name)
                     (not (string-empty-p name))
                     (not (member name shell-names)))
            (lispm-desktop-workspace-ensure name)))))))

(declare-function lispm-desktop-editor-frame "lispm-desktop-editor" ())
(declare-function lispm-desktop-editor-activate "lispm-desktop-editor" ())
(declare-function lispm-desktop-sidebar-current-view "lispm-desktop-sidebar" ())

(defun lispm-desktop-workspace--on-project-switch (dir)
  "Activate the first-class workspace for DIR before `project-switch-project'.
Ensures the Editor frame is targeted even when invoked from Finder or Desktop."
  (when (and (stringp dir) (not (string-empty-p dir)))
    (let* ((root (lispm-desktop-workspace--normalize-root dir))
           (base (file-name-nondirectory root))
           (name (if (string-empty-p base) root base))
           (frame (progn
                    (when (fboundp 'lispm-desktop-editor-activate)
                      (lispm-desktop-editor-activate))
                    (if (fboundp 'lispm-desktop-editor-frame)
                        (lispm-desktop-editor-frame)
                      (selected-frame)))))
      (lispm-desktop-workspace-activate name root frame))))

(defun lispm-desktop-workspace-setup ()
  "Install first-class workspace integration hooks and import legacy tabs."
  (advice-add 'project-switch-project :before #'lispm-desktop-workspace--on-project-switch)
  (lispm-desktop-workspace-import-tabs
   (when (fboundp 'lispm-desktop-editor-frame)
     (lispm-desktop-editor-frame))))

(defun lispm-desktop-workspace-teardown ()
  "Remove advices installed by `lispm-desktop-workspace-setup'."
  (advice-remove 'project-switch-project #'lispm-desktop-workspace--on-project-switch))

(defun lispm-desktop-workspace--apply-buffer-predicate (frame ws)
  "Scope FRAME's `buffer-predicate' to workspace WS."
  (when (frame-live-p frame)
    (set-frame-parameter frame 'buffer-predicate
                         (lambda (buf)
                           (lispm-desktop-workspace-buffer-p buf ws)))))

(defun lispm-desktop-workspace-activate (name &optional directory frame)
  "Activate Editor workspace NAME (creating with DIRECTORY if missing).
Only reconciles the main area on FRAME; chrome side windows stay intact.
Returns non-nil when the workspace was newly created."
  (let* ((frame (or frame (selected-frame)))
         (from (lispm-desktop-workspace-current)))
    (pcase-let ((`(,to . ,fresh) (lispm-desktop-workspace-ensure name directory)))
      (unless (eq from to)
        (let ((lispm-desktop-workspace--switching t))
          (lispm-desktop-workspace-snapshot from frame)
          (unless fresh
            (lispm-desktop-workspace--restore-main to frame))
          (setq lispm-desktop-workspace--active to)
          (lispm-desktop-workspace--apply-buffer-predicate frame to))
        (run-hook-with-args 'lispm-desktop-workspace-after-switch-functions from to))
      fresh)))

(defun lispm-desktop-workspace-show-alone-in-main (buffer &optional frame)
  "Show BUFFER as the sole main-area buffer of the active workspace.
Chrome side windows are preserved untouched."
  (let* ((frame (or frame (selected-frame)))
         (ws (lispm-desktop-workspace-current))
         (leaf (lispm-desktop-workspace--converge-main-leaf frame)))
    (set-window-buffer leaf buffer)
    (select-window leaf)
    (setf (lispm-desktop-workspace-member-buffers ws)
          (if (lispm-desktop-workspace--member-buffer-p buffer) (list buffer) nil)
          (lispm-desktop-workspace-primary-buffer ws) buffer
          (lispm-desktop-workspace-layout ws) nil)
    (lispm-desktop-workspace--apply-buffer-predicate frame ws)
    buffer))

(defun lispm-desktop-workspace-create (name)
  "Interactively switch to or create Editor workspace NAME."
  (interactive
   (list (completing-read "Select or create workspace: "
                          (lispm-desktop-workspace-names) nil nil)))
  (let ((trimmed (string-trim name)))
    (unless (string-empty-p trimmed)
      (lispm-desktop-workspace-activate trimmed))))

(defun lispm-desktop-workspace-close (&optional name frame)
  "Close workspace NAME (defaulting to current) unless it is the last one."
  (interactive)
  (let* ((frame (or frame (selected-frame)))
         (target (if name
                     (lispm-desktop-workspace-find name)
                   (lispm-desktop-workspace-current))))
    (when (and target (> (length lispm-desktop-workspace--registry) 1))
      (let* ((remaining (delq target lispm-desktop-workspace--registry))
             (next (car remaining)))
        (setq lispm-desktop-workspace--registry remaining)
        (when (eq target lispm-desktop-workspace--active)
          (setq lispm-desktop-workspace--active next)
          (let ((lispm-desktop-workspace--switching t))
            (lispm-desktop-workspace--restore-main next frame)
            (lispm-desktop-workspace--apply-buffer-predicate frame next))
          (run-hook-with-args 'lispm-desktop-workspace-after-switch-functions target next))
        t))))

(defun lispm-desktop-workspace-track-frame (&optional frame)
  "Record live main-area buffers on FRAME into the active workspace."
  (unless lispm-desktop-workspace--switching
    (let ((frame (or frame (selected-frame))))
      (when (and (frame-live-p frame)
                 (eq (frame-parameter frame 'lispm-desktop-app) 'editor))
        (dolist (win (lispm-desktop-workspace--main-windows frame))
          (lispm-desktop-workspace-add-buffer (window-buffer win)))))))

(provide 'lispm-desktop-workspace)
;;; lispm-desktop-workspace.el ends here
