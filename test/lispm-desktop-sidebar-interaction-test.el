;; -*- lexical-binding: t; -*-
;;; lispm-desktop-sidebar-interaction-test.el --- Sidebar interaction tests

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Exercise real side windows with synthetic sessions and no transcript IO.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-desktop-agent-list)
(require 'lispm-desktop-shells)

(defun lispm-desktop-sidebar-test--task (number)
  "Return a fresh session with NUMBER indicating its opening order."
  (let ((time (- (float-time) number)))
    (list :agent 'demo :id (number-to-string number) :cwd "~/demo/"
          :title (format "Task %d" number) :time time :started time)))

(defun lispm-desktop-sidebar-test--with-list (reader check)
  "Run CHECK with the agents window selected and READER as its only source."
  (let* ((lispm-agents-defined
          `((demo :name "Demo" :icon (identity "D" nil) :sessions ,reader)))
         (lispm-agents-session-readers `((demo . ,reader)))
         (lispm-agents--archived nil)
         (lispm-agents--session-parents nil)
         (lispm-agents--effective-archive nil)
         (lispm-desktop-agent-list--last-used nil)
         (lispm-desktop-agent-list-state-signal (lispm-ui-signal nil #'equal))
         (lispm-desktop-sidebar-views (copy-tree lispm-desktop-sidebar-views))
         (buffer (generate-new-buffer " *sidebar-test*")))
    (setf (plist-get (alist-get 'agents lispm-desktop-sidebar-views) :buffer)
          (buffer-name buffer))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (with-selected-window (lispm-desktop-sidebar--show-list 'agents)
            (funcall check)))
      (kill-buffer buffer))))

(defun lispm-desktop-sidebar-test--id-at (position)
  "Return the session id at POSITION."
  (plist-get (get-text-property position 'lispm-agents-session) :id))

(ert-deftest lispm-desktop-sidebar-interaction-keeps-action-and-viewport ()
  "A reader arrival ahead of point moves both anchors with their sessions."
  (let ((tasks (mapcar #'lispm-desktop-sidebar-test--task (number-sequence 1 50))))
    (lispm-desktop-sidebar-test--with-list
     (lambda () tasks)
     (lambda ()
       (lispm-desktop-agent-list--toggle-expanded
        (plist-get (car (lispm-agents-group-by-directory tasks nil)) :key))
       (goto-char (point-min))
       (forward-line 25)
       (set-window-start nil (point))
       (forward-line 3)
       (forward-char 2)
       (should (equal (lispm-desktop-sidebar-test--id-at (point)) "27"))
       (push (lispm-desktop-sidebar-test--task 0) tasks)
       (lispm-desktop-agent-list--redraw)
       (should (equal (lispm-desktop-sidebar-test--id-at (window-start)) "24"))
       (should (= (- (point) (line-beginning-position)) 2))
       (let ((target nil))
         (cl-letf (((symbol-function 'lispm-agents-toggle-archive-session)
                    (lambda (session) (setq target (plist-get session :id)))))
           (call-interactively (key-binding (kbd "a"))))
         (should (equal target "27")))))))

(ert-deftest lispm-desktop-sidebar-interaction-missing-target-is-inert ()
  "The next row must never inherit an archive action when a session vanishes."
  (let ((tasks (mapcar #'lispm-desktop-sidebar-test--task '(1 2 3))))
    (lispm-desktop-sidebar-test--with-list
     (lambda () tasks)
     (lambda ()
       (goto-char (point-min))
       (forward-line 2)
       (should (equal (lispm-desktop-sidebar-test--id-at (point)) "1"))
       (setq tasks (cdr tasks))
       (lispm-desktop-agent-list--redraw)
       (should-not (button-at (point)))
       (should-error (lispm-desktop-agent-list--session-at-point) :type 'user-error)))))

(ert-deftest lispm-desktop-sidebar-interaction-fold-reuses-one-project ()
  "Repeated disclosure updates must leave unrelated projects untouched."
  (let* ((other (plist-put (lispm-desktop-sidebar-test--task 20) :cwd "~/second/"))
         (tasks (cons other (mapcar #'lispm-desktop-sidebar-test--task (number-sequence 1 12)))))
    (lispm-desktop-sidebar-test--with-list
     (lambda () tasks)
     (lambda ()
       (let* ((model lispm-desktop-agent-list--model)
              (group (car (lispm-desktop-agent-list--model-groups model)))
              (key (plist-get group :key))
              (other-row (text-property-any (point-min) (point-max) 'lispm-agents-session other))
              (action (get-text-property other-row 'action)))
         (cl-flet ((unexpected (&rest _) (ert-fail "Rebuilt the session model on disclosure")))
           (cl-letf (((symbol-function 'lispm-agents-sessions-snapshot) #'unexpected)
                     ((symbol-function 'lispm-agents-group-by-directory) #'unexpected)
                     ((symbol-function 'lispm-agents-session-tree) #'unexpected))
             (dotimes (_ 2)
               (lispm-desktop-agent-list--toggle-fold group)
               (should (= (count-lines (point-min) (point-max)) 4))
               (should (assoc key (plist-get (lispm-ui-signal-get
                                               lispm-desktop-agent-list-state-signal)
                                              :folds)))
               (lispm-desktop-agent-list--toggle-fold group)
               (should (= (count-lines (point-min) (point-max)) 10)))
             (lispm-desktop-agent-list--toggle-expanded key)
             (should (= (count-lines (point-min) (point-max)) 17))
             (should (text-property-any (point-min) (point-max) 'action action)))))))))

(ert-deftest lispm-desktop-sidebar-interaction-resize-does-not-invalidate ()
  "Geometry changes only fit cached data; explicit refresh still reads it."
  (let* ((reads 0)
         (invalidations 0)
         (lispm-agents-reread-sessions-hook (list (lambda () (cl-incf invalidations)))))
    (lispm-desktop-sidebar-test--with-list
     (lambda () (cl-incf reads) (list (lispm-desktop-sidebar-test--task reads)))
     (lambda ()
       (should (= reads 1))
       (dotimes (_ 4)
         (window-resize (selected-window) 1 t t)
         (lispm-desktop-sidebar--refit-columns (selected-window))
         (should (= (lispm-desktop-sidebar--row-width) lispm-desktop-sidebar--columns-width)))
       (should (= invalidations 0))
       (should (= reads 1))
       (lispm-desktop-agent-list-refresh)
       (should (= invalidations 1))
       (should (= reads 2))
       (goto-char (point-min))
       (forward-line 2)
       (should (equal (lispm-desktop-sidebar-test--id-at (point)) "2"))))))

(provide 'lispm-desktop-sidebar-interaction-test)
;;; lispm-desktop-sidebar-interaction-test.el ends here
