;; -*- lexical-binding: t; -*-
;;; lispm-desktop-sidebar-layout.el --- Main panes belonging to each sidebar view

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A workspace has a main layout per view.  Save only the main subtree,
;; leaving side windows, title strips and temporary stages to their owners.
;; The registry is supplied by the caller to keep this module independent
;; of any particular view or the sidebar that dispatches transitions.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'tab-bar)
(require 'lispm-desktop-platinum)

(cl-defstruct (lispm-desktop-sidebar-layout
               (:constructor lispm-desktop-sidebar-layout--make))
  "Primary buffer and optional window state for a homogeneous split."
  primary buffers state)

(defvar lispm-desktop-sidebar--main-memory (make-hash-table :test #'eq :weakness 'key)
  "Map each live workspace token to its saved layouts by sidebar view.")

(defun lispm-desktop-sidebar-layout--workspace ()
  "Attach a stable identity to the current workspace and return it.
Prefers the active `lispm-desktop-workspace' ID when available; falls back
to a plain tab parameter token or the selected frame."
  (cond
   ((and (bound-and-true-p lispm-desktop-workspace--active)
         (fboundp 'lispm-desktop-workspace-id))
    (lispm-desktop-workspace-id lispm-desktop-workspace--active))
   ((when-let* ((tab (tab-bar--current-tab-find)))
      (or (alist-get 'lispm-desktop-sidebar-id tab)
          (setf (alist-get 'lispm-desktop-sidebar-id (cdr tab)) (list (float-time))))))
   (t (selected-frame))))

(defun lispm-desktop-sidebar-layout--stage-p (window)
  "Return non-nil when WINDOW belongs to a temporary stage."
  (or (window-parameter window 'lispm-ui-stage)
      (window-parameter window 'lispm-stage)))

(defun lispm-desktop-sidebar-layout--belongs-p (window predicate)
  "Return non-nil if WINDOW is a persistent pane satisfying PREDICATE."
  (and (window-live-p window)
       (lispm-desktop-platinum-main-window-p window)
       (not (lispm-desktop-sidebar-layout--stage-p window))
       (funcall predicate (window-buffer window))))

(defun lispm-desktop-sidebar-layout--owner (views destination)
  "Infer the hidden sidebar's owner from VIEWS, excluding DESTINATION."
  (let ((main (lispm-desktop-platinum-main-window)))
    (car (seq-find
          (lambda (entry)
            (when-let* (((not (eq (car entry) destination)))
                        (predicate (plist-get (cdr entry) :main-predicate)))
              (lispm-desktop-sidebar-layout--belongs-p main predicate)))
          views))))

(defun lispm-desktop-sidebar-layout--capture (predicate)
  "Record a layout for PREDICATE without capturing unrelated windows."
  (let* ((main (window-main-window))
         (panes (let (leaves)
                  (walk-window-subtree (lambda (window) (push window leaves)) main)
                  leaves))
         (eligible (seq-filter (lambda (win)
                                 (lispm-desktop-sidebar-layout--belongs-p win predicate))
                               panes))
         (primary (if (memq (selected-window) eligible)
                      (selected-window)
                    (seq-reduce (lambda (best pane)
                                  (if (> (window-use-time pane) (window-use-time best))
                                      pane best))
                                (cdr eligible) (car eligible)))))
    (when primary
      (lispm-desktop-sidebar-layout--make
       :primary (window-buffer primary)
       :buffers (mapcar #'window-buffer eligible)
       :state (when (and (> (length panes) 1) (= (length panes) (length eligible)))
                (with-selected-window primary
                  (let ((window-persistent-parameters '((window-atom . t))))
                    (window-state-get main))))))))

(defun lispm-desktop-sidebar-layout--remember (workspace views owner)
  "Save the current layout for OWNER in WORKSPACE using VIEWS."
  ;; A temporary buffer may cover the workspace's last eligible pane.
  (when-let* ((predicate (plist-get (alist-get owner views) :main-predicate))
              (layout (lispm-desktop-sidebar-layout--capture predicate)))
    (let ((layouts (gethash workspace lispm-desktop-sidebar--main-memory)))
      (setf (alist-get owner layouts) layout)
      (puthash workspace layouts lispm-desktop-sidebar--main-memory))))

(defun lispm-desktop-sidebar-layout--prepare (predicate)
  "Retain panes satisfying PREDICATE, or one main pane for restoration."
  (dolist (win (lispm-desktop-platinum-main-windows))
    (when (and (not (lispm-desktop-sidebar-layout--belongs-p win predicate))
               (> (length (lispm-desktop-platinum-main-windows)) 1))
      ;; The saved layout owns the group.  Delete one leaf here, since
      ;; deleting the atom could take the entire main window with it.
      (let ((ignore-window-parameters
             (or ignore-window-parameters
                 (and (window-parameter win 'window-atom)
                      (not (window-parameter win 'delete-window))))))
        (delete-window win))))
  (let ((remaining (lispm-desktop-platinum-main-windows)))
    (dolist (win remaining)
      (set-window-parameter win 'lispm-ui-stage nil)
      (set-window-parameter win 'lispm-stage nil))
    remaining))

(defun lispm-desktop-sidebar-layout--restore (layout window predicate)
  "Restore LAYOUT into WINDOW if its buffers still satisfy PREDICATE.
A smaller frame or new size restrictions may prevent splitting.  Undo
partial changes before falling back to one pane in that case."
  (when-let* ((layout)
              (state (lispm-desktop-sidebar-layout-state layout))
              ((eq window (window-main-window)))
              ((seq-every-p (lambda (buffer)
                              (and (buffer-live-p buffer) (funcall predicate buffer)))
                            (lispm-desktop-sidebar-layout-buffers layout))))
    (let ((before (current-window-configuration)))
      (condition-case-unless-debug nil
          (progn
            ;; Restore the saved primary only when focus was in the main area.
            (if (eq (selected-window) window)
                (window-state-put state window)
              (save-selected-window (window-state-put state window)))
            t)
        (error (set-window-configuration before) nil)))))

(defun lispm-desktop-sidebar-layout--fallback (layout predicate fallback)
  "Choose a live primary from LAYOUT, PREDICATE or FALLBACK."
  (let ((saved (and layout (lispm-desktop-sidebar-layout-primary layout))))
    (or (and (buffer-live-p saved) (funcall predicate saved) saved)
        (and layout
             (seq-find (lambda (buffer)
                         (and (buffer-live-p buffer) (funcall predicate buffer)))
                       (lispm-desktop-sidebar-layout-buffers layout)))
        (and fallback (let ((buffer (funcall fallback))) (and (buffer-live-p buffer) buffer)))
        (seq-find predicate (buffer-list (selected-frame)))
        (get-buffer-create "*scratch*"))))

(defun lispm-desktop-sidebar-layout--show-target (target select)
  "Display TARGET in its current pane or the active one, focusing it if SELECT."
  (let* ((panes (lispm-desktop-platinum-main-windows))
         (win (or (seq-find (lambda (pane) (eq (window-buffer pane) target)) panes)
                  (lispm-desktop-platinum-main-window))))
    (when (and (window-live-p win) (memq win panes))
      (unless (eq (window-buffer win) target)
        (set-window-dedicated-p win nil)
        (window--display-buffer target win 'reuse nil))
      (if select (select-window win) (save-selected-window (select-window win))))))

(defun lispm-desktop-sidebar-layout-transition (change restore-view)
  "Run CHANGE, restoring the layout and calling RESTORE-VIEW on failure.
Protect the whole switch, including the first render in the new sidebar."
  (let* ((before (let ((window-persistent-parameters
                        (append '((window-atom . t) (lispm-stage . t) (lispm-ui-stage . t))
                                window-persistent-parameters)))
                   (current-window-configuration)))
         ;; The configuration omits point in the current buffer.
         (focus (selected-window))
         (position (window-point focus))
         complete)
    (unwind-protect
        (prog1 (funcall change)
          (setq complete t))
      (unless complete
        (set-window-configuration before)
        (when (window-live-p focus)
          (set-window-point focus position))
        (funcall restore-view)))))

(defun lispm-desktop-sidebar-layout-sync (views from to &optional target select)
  "Switch main panes FROM one of VIEWS TO another.
A live TARGET belonging to the destination takes precedence over the
saved primary.  SELECT non-nil gives the target keyboard focus."
  (let* ((spec (alist-get to views))
         (predicate (plist-get spec :main-predicate))
         (valid (and (buffer-live-p target) (or (not predicate) (funcall predicate target)))))
    (when predicate
      (let* ((workspace (lispm-desktop-sidebar-layout--workspace))
             (owner (or from (lispm-desktop-sidebar-layout--owner views to)))
             (saved (alist-get to (gethash workspace lispm-desktop-sidebar--main-memory))))
        (when owner (lispm-desktop-sidebar-layout--remember workspace views owner))
        (let* ((panes (lispm-desktop-sidebar-layout--prepare predicate))
               (primary (car panes)))
          (unless (or (null primary)
                      (seq-some (lambda (win) (funcall predicate (window-buffer win))) panes)
                      (lispm-desktop-sidebar-layout--restore saved primary predicate)
                      valid)
            (set-window-dedicated-p primary nil)
            (set-window-buffer primary
                               (lispm-desktop-sidebar-layout--fallback
                                saved predicate (plist-get spec :main-fallback)))))))
    (when valid
      (lispm-desktop-sidebar-layout--show-target target select))))

(defun lispm-desktop-sidebar--keep-width (window)
  "Preserve the width sidebar WINDOW has now, whatever changed it.
Emacs preserves the width of a window's text, and forgets it as soon as
that changes, as when the scroll bar widens the right fringe after the
sidebar is shown, or a drag of its edge or \\[enlarge-window-horizontally]
resizes it; the frame narrowing would then squeeze the sidebar with the
main area.  This is a buffer-local `window-size-change-functions' function."
  (when (window-parameter window 'window-side)
    (window-preserve-size window t t)))

(defvar-local lispm-desktop-sidebar--refit-timer nil
  "Pending trailing-edge resize refit for this sidebar.")

(defun lispm-desktop-sidebar-layout-refit (window needed draw)
  "Coalesce WINDOW's resize requests and call DRAW with WINDOW when NEEDED.
DRAW rechecks the width before rebuilding.  Select WINDOW temporarily so
frame-sensitive measurements use its frame, even after focus has moved."
  (with-current-buffer (window-buffer window)
    (when (timerp lispm-desktop-sidebar--refit-timer)
      (cancel-timer lispm-desktop-sidebar--refit-timer)
      (setq lispm-desktop-sidebar--refit-timer nil))
    (if noninteractive
        (with-selected-window window (funcall draw window))
      (when needed
        (let ((buffer (current-buffer)) timer)
          (setq timer
                (run-at-time
                 0.2 nil
                 (lambda ()
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (when (eq timer lispm-desktop-sidebar--refit-timer)
                         (setq lispm-desktop-sidebar--refit-timer nil)
                         (when (and (window-live-p window)
                                    (eq (window-buffer window) buffer))
                           (with-selected-window window
                             (funcall draw window))))))))
                lispm-desktop-sidebar--refit-timer timer))))))

(provide 'lispm-desktop-sidebar-layout)
;;; lispm-desktop-sidebar-layout.el ends here
