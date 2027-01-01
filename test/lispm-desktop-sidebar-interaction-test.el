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

(defun lispm-desktop-sidebar-test--with-list (reader check &optional live)
  "Run CHECK in the selected agents window with READER and optional LIVE buffer."
  (let* ((lispm-agents-defined
          `((demo :name "Demo" :icon (identity "D" nil) :sessions ,reader
                  :buffer-p ,(and live (lambda (buffer) (eq buffer live))))))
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

(ert-deftest lispm-desktop-sidebar-interaction-disclosure-keeps-action ()
  "A new child must not change Return from resume to disclosure or vice versa."
  (let* ((parent (lispm-desktop-sidebar-test--task 1))
         (child (plist-put (lispm-desktop-sidebar-test--task 2) :parent "1"))
         (tasks (list parent))
         resumed)
    (lispm-desktop-sidebar-test--with-list
     (lambda () tasks)
     (lambda ()
       ;; The second character of a leaf becomes a triangle on reader arrival.
       (goto-char (1+ (text-property-any (point-min) (point-max) 'lispm-agents-session parent)))
       (setq tasks (list parent child))
       (lispm-desktop-agent-list--redraw)
       (cl-letf (((symbol-function 'lispm-agents-resume-session)
                  (lambda (session) (setq resumed session))))
         (call-interactively (key-binding (kbd "RET"))))
       (should (eq resumed parent))
       (goto-char (text-property-any (point-min) (point-max)
                                     'lispm-desktop-agent-list-triangle t))
       (lispm-desktop-agent-list--redraw)
       (should (get-text-property (point) 'lispm-desktop-agent-list-triangle))
       (setq tasks (list parent))
       (lispm-desktop-agent-list--redraw)
       (should-not (button-at (point)))
       ;; Return on the inert heading must not try to edit the read-only list.
       (call-interactively (key-binding (kbd "RET")))))))

(ert-deftest lispm-desktop-sidebar-interaction-narrower-row-keeps-action ()
  "Keep a selection near the old right edge inside the shortened button."
  (let ((task (lispm-desktop-sidebar-test--task 1)))
    (setf (plist-get task :title) (make-string 100 ?a))
    (lispm-desktop-sidebar-test--with-list
     (lambda () (list task))
     (lambda ()
       (window-resize (selected-window) 20 t t)
       (lispm-desktop-sidebar--refit-columns (selected-window))
       (goto-char (text-property-any (point-min) (point-max) 'lispm-agents-session task))
       (goto-char (1- (line-end-position)))
       (window-resize (selected-window) -20 t t)
       (lispm-desktop-sidebar--refit-columns (selected-window))
       (should (eq (lispm-desktop-agent-list--session-at-point) task))))))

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

(ert-deftest lispm-desktop-sidebar-interaction-exit-before-idle-refresh ()
  "An exited session stays selectable on disclosure and resize until refresh."
  (with-temp-buffer
    (setq-local default-directory (expand-file-name "~/demo/")
                lispm-agents-buffer-session-id "1")
    (let ((live (current-buffer))
          (task (lispm-desktop-sidebar-test--task 1))
          (lispm-agents-status-functions
           (list (lambda (buffer) (should (buffer-live-p buffer)) nil))))
      (lispm-desktop-sidebar-test--with-list
       (lambda () (list task))
       (lambda ()
         (let ((group (car (lispm-desktop-agent-list--model-groups
                            lispm-desktop-agent-list--model))))
           (should (text-property-any (point-min) (point-max)
                                      'lispm-desktop-agent-list-buffer live))
           (kill-buffer live)
           (lispm-desktop-agent-list--toggle-fold group)
           (lispm-desktop-agent-list--toggle-fold group)
           (goto-char (text-property-any (point-min) (point-max) 'lispm-agents-session task))
           (should-not (get-text-property (point) 'lispm-desktop-agent-list-buffer))
           (lispm-desktop-sidebar-preserve-rows #'lispm-desktop-agent-list--refit)
           (should (eq (lispm-desktop-agent-list--session-at-point) task))))
       live))))

(ert-deftest lispm-desktop-sidebar-interaction-live-status-patches-one-row ()
  "Progress leaves the list intact.  A blocked chat changes one row and totals."
  (with-temp-buffer
    (setq-local default-directory (expand-file-name "~/demo/")
                lispm-agents-buffer-session-id "1")
    (let* ((live (current-buffer))
           (tasks (mapcar #'lispm-desktop-sidebar-test--task '(1 2)))
           (reads 0)
           (status '(:state working :progress 10))
           (lispm-agents-status-functions (list (lambda (_) status)))
           (lispm-desktop-agent-list--refresh-timer nil)
           (lispm-desktop-agent-list--pending nil))
      (lispm-desktop-sidebar-test--with-list
       (lambda () (cl-incf reads) tasks)
       (lambda ()
         (let* ((lispm-desktop-agent-list-buffer-name (buffer-name))
                (model lispm-desktop-agent-list--model)
                (group (car (lispm-desktop-agent-list--model-groups model)))
                (second (text-property-any (point-min) (point-max) 'lispm-agents-session (cadr tasks)))
                (action (get-text-property second 'action))
                (tick (buffer-chars-modified-tick))
                (idle nil))
           (goto-char second)
           (cl-letf (((symbol-function 'run-with-idle-timer)
                      (lambda (_delay _repeat fn) (push fn idle) 'timer)))
             (dlet ((lispm-agents-status-buffer live))
               (setq status '(:state working :progress 75))
               (lispm-desktop-agent-list--agents-changed)
               (lispm-desktop-agent-list--agents-changed)
               (should (= (length idle) 1))
               (funcall (pop idle))
               (should (= tick (buffer-chars-modified-tick)))
               (setq status '(:state working :msg "Reading project notes"))
               (lispm-desktop-agent-list--agents-changed)
               (funcall (pop idle))
               (let ((row (text-property-any (point-min) (point-max)
                                             'lispm-desktop-agent-list-buffer live)))
                 (should (string-match-p "Reading project notes"
                                         (get-text-property row 'help-echo))))
               (setq status '(:state blocked :kind permission))
               (lispm-desktop-agent-list--agents-changed)
               (funcall (pop idle))
               (should (string-match-p "1 waiting" lispm-desktop-platinum-info))
               (should (eq (get-text-property (point) 'action) action))
               (should (equal (lispm-desktop-sidebar-test--id-at (point)) "2"))
               (let ((row (text-property-any (point-min) (point-max)
                                             'lispm-desktop-agent-list-buffer live)))
                 (should (eq (get-text-property row 'lispm-agents-session) (car tasks)))
                 (should (equal (get-text-property row 'lispm-desktop-agent-list-project)
                                (plist-get group :key)))
                 (should (button-at row)))
               (lispm-desktop-agent-list--toggle-fold group)
               (setq status '(:state idle))
               (lispm-desktop-agent-list--agents-changed)
               (funcall (pop idle))
               (should-not (text-property-any (point-min) (point-max)
                                              'lispm-desktop-agent-list-buffer live))
               (should (= 0 (plist-get (lispm-desktop-agent-list--model-counts model) :running)))
               (should-not (string-match-p "waiting" lispm-desktop-platinum-info))
               (lispm-desktop-agent-list--toggle-fold group)
               ;; A resize sees an intermediate state before the next idle tick.
               (setq status '(:state working))
               (lispm-desktop-agent-list--agents-changed)
               (lispm-desktop-sidebar-preserve-rows #'lispm-desktop-agent-list--refit)
               (setq status '(:state idle))
               (lispm-desktop-agent-list--agents-changed)
               (funcall (pop idle))
               (let ((row (text-property-any (point-min) (point-max)
                                             'lispm-desktop-agent-list-buffer live)))
                 (goto-char row)
                 (should (string-match-p "idle" (buffer-substring-no-properties
                                                 row (line-end-position)))))
               (should (= reads 1))
               ;; /clear can reuse a chat buffer for another session.
               (with-current-buffer live (setq lispm-agents-buffer-session-id "2"))
               (lispm-desktop-agent-list--agents-changed)
               (funcall (pop idle))
               (should (= reads 2))
               (should (equal (lispm-desktop-sidebar-test--id-at
                               (text-property-any (point-min) (point-max)
                                                  'lispm-desktop-agent-list-buffer live))
                              "2"))))))
       live))))

(ert-deftest lispm-desktop-sidebar-interaction-native-session-lifecycle ()
  "The first prompt, title and session end must bypass a primed metadata cache."
  (with-temp-buffer
    (setq-local default-directory (expand-file-name "~/demo/")
                lispm-agents-buffer-session-id "1"
                lispm-agents-buffer-title "New chat")
    (let ((live (current-buffer)) (sessions nil) (reads 0) (idle nil) shown)
      (lispm-desktop-sidebar-test--with-list
       #'ignore
       (lambda ()
         (let* ((lispm-desktop-agent-list-buffer-name (buffer-name))
                (lispm-desktop-agent-list--refresh-timer nil)
                (lispm-desktop-agent-list--pending nil)
                (lispm-desktop-agent-list--session-cache (make-hash-table))
                (lispm-agents-defined
                 `((lispm :name "LispM" :new ignore :icon (identity "L" nil)
                          :buffer-p ,(lambda (b) (eq b live))
                          :sessions ,(lambda () (cl-incf reads) sessions))))
                (lispm-agents-show-function (lambda (buffer) (setq shown buffer)))
                (lispm-agents-session-readers nil)
                (lispm-agents-read-sessions-function #'lispm-agents-read-sessions)
                (lispm-agents-sessions-changed-hook nil)
                (noninteractive nil))
           (add-function :around lispm-agents-read-sessions-function
                         #'lispm-desktop-agent-list--cached-read-sessions)
           (lispm-desktop-agent-list--redraw)
           (lispm-desktop-agent-list--redraw)
           (should (= reads 1))
           (let ((row (text-property-any (point-min) (point-max)
                                         'lispm-desktop-agent-list-buffer live)))
             (should-not (get-text-property row 'lispm-agents-session))
             (button-activate (button-at row))
             (should (eq shown live)))
           (cl-letf (((symbol-function 'run-with-idle-timer)
                      (lambda (_delay _repeat fn) (push fn idle) 'timer)))
             (setq sessions (list (plist-put (lispm-desktop-sidebar-test--task 1) :agent 'lispm)))
             (dlet ((lispm-agents-status-buffer live))
               (lispm-desktop-agent-list--agents-changed)
               (funcall (pop idle))
               (should (= reads 2))
               (should (text-property-any (point-min) (point-max) 'lispm-agents-session (car sessions)))
               (lispm-desktop-agent-list--agents-changed)
               (funcall (pop idle))
               (should (= reads 2)))
             (setq sessions (list (plist-put (copy-sequence (car sessions)) :title "Renamed")))
             (lispm-desktop-agent-list--native-changed 'agent)
             (funcall (pop idle))
             (should (= reads 3))
             (should (string-match-p "Renamed" (buffer-string)))
             ;; The session-end hook runs before the chat buffer dies.
             (lispm-desktop-agent-list--native-changed 'agent)
             (kill-buffer live)
             (funcall (pop idle))
             (should-not (text-property-any (point-min) (point-max)
                                            'lispm-desktop-agent-list-buffer live))
             (should (text-property-any (point-min) (point-max)
                                        'lispm-agents-session (car sessions))))))))))

(ert-deftest lispm-desktop-sidebar-interaction-structural-refresh-wins ()
  "Reader arrivals supersede pending statuses, regardless of event order."
  (let ((reads 0)
        (lispm-desktop-agent-list--refresh-timer nil)
        (lispm-desktop-agent-list--pending nil))
    (lispm-desktop-sidebar-test--with-list
     (lambda () (cl-incf reads) (list (lispm-desktop-sidebar-test--task 1)))
     (lambda ()
       (let ((lispm-desktop-agent-list-buffer-name (buffer-name))
             (idle nil))
         (cl-letf (((symbol-function 'run-with-idle-timer)
                    (lambda (_delay _repeat fn) (push fn idle) 'timer))
                   ((symbol-function 'lispm-desktop-agent-list--update-status)
                    (lambda (&rest _) (ert-fail "Reader arrival lost"))))
           (dolist (order '((status arrival) (arrival status)))
             (dolist (event order)
               (if (eq event 'arrival)
                   (lispm-desktop-agent-list--sessions-arrived)
                 (lispm-desktop-agent-list--refresh-when-idle (current-buffer))))
             (should (= (length idle) 1))
             (funcall (pop idle)))
           (should (= reads 3))))))))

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

(defun lispm-desktop-sidebar-test--with-panes (check)
  "Run CHECK with two conversation panes and a left sidebar."
  (let* ((a (generate-new-buffer " *conversation-a*"))
         (b (generate-new-buffer " *conversation-b*"))
         (shell (generate-new-buffer " *empty-shell*"))
         (left-list (generate-new-buffer " *agent-list*"))
         (right-list (generate-new-buffer " *shell-list*"))
         (lispm-desktop-sidebar--main-memory (make-hash-table :test #'eq :weakness 'key))
         (lispm-desktop-sidebar-view-signal (lispm-ui-signal nil #'eq))
         (lispm-desktop-sidebar-prepare-function nil)
         (lispm-desktop-sidebar-change-hook nil)
         (lispm-desktop-sidebar-views (copy-tree lispm-desktop-sidebar-views)))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (dolist (buffer (list a b))
            (with-current-buffer buffer
              (setq-local lispm-desktop-conversation-buffer t)
              (dotimes (line 100) (insert (format "Line %03d\n" line)))
              (set-buffer-modified-p nil)))
          (with-current-buffer shell (lispm-desktop-shell-empty-mode))
          (setf (plist-get (alist-get 'agents lispm-desktop-sidebar-views) :buffer)
                (buffer-name left-list)
                (plist-get (alist-get 'shells lispm-desktop-sidebar-views) :buffer)
                (buffer-name right-list)
                (plist-get (alist-get 'shells lispm-desktop-sidebar-views) :main-fallback)
                (lambda () shell))
          (dolist (view '(agents shells))
            (setf (plist-get (alist-get view lispm-desktop-sidebar-views) :render) #'ignore))
          (switch-to-buffer a)
          (lispm-desktop-sidebar-select 'agents)
          (let* ((left (lispm-desktop-platinum-main-window))
                 (right (split-window left nil 'right)))
            (set-window-buffer right b)
            (select-window right)
            (set-window-point left 150)
            (set-window-start left 118)
            (set-window-point right 370)
            (set-window-start right 334)
            (funcall check a b)))
      (dolist (buffer (list a b shell left-list right-list))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest lispm-desktop-sidebar-interaction-split-restores-position-and-focus ()
  "Restore both panes and the selected conversation, keeping the sidebar."
  (lispm-desktop-sidebar-test--with-panes
   (lambda (a b)
     (let ((sidebar (window-with-parameter 'window-side 'left))
           (sizes (mapcar #'window-total-width (lispm-desktop-platinum-main-windows))))
       (lispm-desktop-sidebar-select 'shells)
       (should (= 1 (length (lispm-desktop-platinum-main-windows))))
       (should-not (get-buffer-window a))
       (should-not (get-buffer-window b))
       (lispm-desktop-sidebar-select 'agents)
       (let ((panes (lispm-desktop-platinum-main-windows)))
         (should (eq sidebar (window-with-parameter 'window-side 'left)))
         (should (equal (mapcar #'window-buffer panes) (list a b)))
         (should (equal (mapcar #'window-total-width panes) sizes))
         (should (equal (mapcar #'window-point panes) '(150 370)))
         (should (equal (mapcar #'window-start panes) '(118 334)))
         (should (eq (window-buffer (selected-window)) b)))))))

(ert-deftest lispm-desktop-sidebar-interaction-split-respects-sidebar-focus ()
  "Restoring a split keeps sidebar focus unless the target requests it."
  (lispm-desktop-sidebar-test--with-panes
   (lambda (a b)
     (let ((sidebar (window-with-parameter 'window-side 'left)))
       (select-window sidebar)
       (lispm-desktop-sidebar-select 'shells)
       (lispm-desktop-sidebar-ensure 'agents b nil)
       (should (eq (selected-window) sidebar))
       (should (get-buffer-window a))
       (lispm-desktop-sidebar-select 'shells)
       (lispm-desktop-sidebar-ensure 'agents a t)
       (should (eq (window-buffer (selected-window)) a))))))

(ert-deftest lispm-desktop-sidebar-interaction-buried-chat-keeps-workspace ()
  "An unrelated buffer must not erase this workspace's last chat."
  (lispm-desktop-sidebar-test--with-panes
   (lambda (foreign local)
     (delete-window (get-buffer-window foreign))
     ;; The frame's most recent conversation may belong to another workspace.
     (setf (plist-get (alist-get 'agents lispm-desktop-sidebar-views) :main-fallback)
           (lambda () foreign))
     (lispm-desktop-sidebar-select 'shells)
     (lispm-desktop-sidebar-select 'agents)
     (should (eq (window-buffer) local))
     (with-temp-buffer
       (set-window-buffer (selected-window) (current-buffer))
       (lispm-desktop-sidebar-select 'shells)
       (lispm-desktop-sidebar-select 'agents)
       (should (eq (window-buffer) local))))))

(ert-deftest lispm-desktop-sidebar-interaction-atomic-main-split ()
  "Switch away from an atomic group without removing the whole main window."
  (lispm-desktop-sidebar-test--with-panes
   (lambda (a b)
     (window-make-atom (window-main-window))
     (lispm-desktop-sidebar-select 'shells)
     (should (eq (lispm-desktop-sidebar-current-view) 'shells))
     (should (eq (lispm-ui-signal-get lispm-desktop-sidebar-view-signal) 'shells))
     (should (window-live-p (window-main-window)))
     (should-not (window-atom-root (window-main-window)))
     (lispm-desktop-sidebar-select 'agents)
     (should (eq (window-buffer) b))
     (let ((panes (lispm-desktop-platinum-main-windows)))
       (should (equal (mapcar #'window-buffer panes) (list a b)))
       (dolist (pane panes)
         (should (eq (window-atom-root pane) (window-main-window))))))))

(ert-deftest lispm-desktop-sidebar-interaction-failed-switch-keeps-view-signal ()
  "A rejected layout change must not publish the requested sidebar view."
  (lispm-desktop-sidebar-test--with-panes
   (lambda (a _b)
     (let* ((pane (get-buffer-window a))
            (old (window-parameter pane 'delete-window)))
       (unwind-protect
           (progn
             (set-window-parameter pane 'delete-window
                                   (lambda (_) (user-error "Pane held by its owner")))
             (should-error (lispm-desktop-sidebar-select 'shells) :type 'user-error))
         (set-window-parameter pane 'delete-window old)))
     (should (eq (lispm-desktop-sidebar-current-view) 'agents))
     (should (eq (lispm-ui-signal-get lispm-desktop-sidebar-view-signal) 'agents)))))

(ert-deftest lispm-desktop-sidebar-interaction-atomic-refusal-rolls-back ()
  "A veto on the second pane restores the first pane and its atomic group."
  (lispm-desktop-sidebar-test--with-panes
   (lambda (a b)
     (with-temp-buffer
       (setq-local lispm-desktop-conversation-buffer t)
       (set-window-buffer (split-window-below) (current-buffer))
       (window-make-atom (window-main-window))
       (let* ((panes (lispm-desktop-platinum-main-windows))
              (owner (cadr panes))
              (focus (selected-window)))
         (unwind-protect
             (progn
               (set-window-parameter owner 'delete-window
                                     (lambda (_) (user-error "Pane held by its owner")))
               (should-error (lispm-desktop-sidebar-select 'shells) :type 'user-error))
           (set-window-parameter owner 'delete-window nil))
         (should (equal (lispm-desktop-platinum-main-windows) panes))
         (should (equal (mapcar #'window-buffer panes) (list a b (current-buffer))))
         (should (eq focus (selected-window)))
         (dolist (pane panes)
           (should (eq (window-atom-root pane) (window-main-window))))
         (should (eq (lispm-desktop-sidebar-current-view) 'agents))
         (should (eq (lispm-ui-signal-get lispm-desktop-sidebar-view-signal) 'agents)))))))

(ert-deftest lispm-desktop-sidebar-interaction-render-error-rolls-back ()
  "A failed first render must restore the visible list, panes and focus."
  (lispm-desktop-sidebar-test--with-panes
   (lambda (a b)
     (let ((sidebar (window-with-parameter 'window-side 'left)))
       (select-window sidebar)
       (setf (plist-get (alist-get 'shells lispm-desktop-sidebar-views) :render)
             (lambda () (user-error "Cannot render this list")))
       (should-error (lispm-desktop-sidebar-select 'shells) :type 'user-error)
       (should (eq (lispm-desktop-sidebar-current-view) 'agents))
       (should (eq (lispm-ui-signal-get lispm-desktop-sidebar-view-signal) 'agents))
       (should (eq (selected-window) sidebar))
       (let ((panes (lispm-desktop-platinum-main-windows)))
         (should (equal (mapcar #'window-buffer panes) (list a b)))
         (should (equal (mapcar #'window-point panes) '(150 370)))
         (should (equal (mapcar #'window-start panes) '(118 334))))))))

(ert-deftest lispm-desktop-sidebar-interaction-dead-primary-keeps-survivor ()
  "A dead pane cannot revive as another buffer or break the next switch."
  (lispm-desktop-sidebar-test--with-panes
   (lambda (a b)
     (lispm-desktop-sidebar-select 'shells)
     (kill-buffer b)
     (lispm-desktop-sidebar-select 'agents)
     (should (equal (mapcar #'window-buffer (lispm-desktop-platinum-main-windows))
                    (list a))))))

(ert-deftest lispm-desktop-sidebar-interaction-identical-tab-names-are-independent ()
  "A split from another tab never displaces this tab's single pane."
  (let* ((lispm-desktop-workspace--active nil)
         (first (list 'current-tab (cons 'name "Demo") (cons 'explicit-name t)))
         (second (copy-tree first))
         (current first)
         (tab-bar-tabs-function (lambda (&optional _frame) (list current))))
    (lispm-desktop-sidebar-test--with-panes
     (lambda (a b)
       (lispm-desktop-sidebar-select 'shells)
       (setq current second)
       (lispm-desktop-sidebar-ensure 'agents a t)
       (should (equal (mapcar #'window-buffer (lispm-desktop-platinum-main-windows))
                      (list a)))
       (lispm-desktop-sidebar-select 'shells)
       (setq current first)
       (setf (alist-get 'name current) "Renamed")
       (lispm-desktop-sidebar-select 'agents)
       (should (equal (mapcar #'window-buffer (lispm-desktop-platinum-main-windows))
                      (list a b)))))))

(ert-deftest lispm-desktop-sidebar-interaction-empty-starts-the-requested-agent ()
  "Each empty list button launches its own provider, at both widths."
  (dolist (width '(20 400))
    (let* ((started nil)
           (lispm-desktop-agent-list--last-used nil)
           (lispm-agents-defined
            `((lispm :name "LispM" :icon (identity "L" nil) :sessions ignore
                     :command ,(lambda () (interactive) (push 'lispm started)))
              (demo :name "Demo" :icon (identity "D" nil) :sessions ignore
                    :command ,(lambda () (interactive) (push 'demo started)))))
           (lispm-agents-session-readers nil)
           (lispm-desktop-agent-list-state-signal (lispm-ui-signal nil #'equal)))
      (with-temp-buffer
        (lispm-desktop-agent-list-mode)
        (cl-letf (((symbol-function 'lispm-desktop-sidebar--row-width) (lambda () width))
                  ((symbol-function 'lispm-agents-live-buffers) #'ignore))
          (lispm-desktop-agent-list--render)
          (goto-char (point-min))
          (should-not (button-at (point)))
          (dolist (name '("LispM" "Demo"))
            (forward-button 1)
            (should (equal (get-text-property (point) 'lispm-ui-label)
                           (lispm-desktop-tr "New %s Session" name)))
            (push-button))
          (should (equal started '(demo lispm))))))))

(ert-deftest lispm-desktop-sidebar-interaction-empty-no-provider-offers-controls ()
  "A user without any installed providers gets a working settings action."
  (let ((lispm-agents-defined nil)
        (lispm-desktop-agent-list-state-signal (lispm-ui-signal nil #'equal))
        (opened nil))
    (with-temp-buffer
      (lispm-desktop-agent-list-mode)
      (cl-letf (((symbol-function 'lispm-desktop-settings-open-folder)
                 (lambda () (setq opened t)))
                ((symbol-function 'lispm-agents-live-buffers) #'ignore))
        (lispm-desktop-agent-list--render)
        (goto-char (point-min))
        (forward-button 1)
        (should (equal (get-text-property (point) 'lispm-ui-label)
                       (lispm-desktop-tr "Control Panels")))
        (push-button)
        (should opened)))))

(provide 'lispm-desktop-sidebar-interaction-test)
;;; lispm-desktop-sidebar-interaction-test.el ends here
