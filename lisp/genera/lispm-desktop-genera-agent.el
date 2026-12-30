;;; lispm-desktop-genera-agent.el --- Agent for Genera  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-genera.el.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-surface)

(declare-function lispm-desktop-genera--listener-surface-p "genera/lispm-desktop-genera-listener" (&optional buffer))
(declare-function lispm-desktop-genera--update-listener-row "genera/lispm-desktop-genera-listener" (win))

;;;; Dynamic Lisp Listener 1 (LispM-adapted root screen)

(defun lispm-desktop-genera--xml-escape (text)
  "Escape XML special characters in TEXT for inline SVG rendering."
  (let ((s (or text "")))
    (setq s (string-replace "&" "&amp;" s))
    (setq s (string-replace "<" "&lt;" s))
    (setq s (string-replace ">" "&gt;" s))
    (string-replace "\"" "&quot;" s)))

(defvar lispm-desktop-genera--lambda-data-uri nil
  "Cached base64 PNG data URI for LispM's rainbow lambda logo.")

(defvar-local lispm-desktop-genera--welcome-hits nil
  "Hit rectangles ((KEY LEFT TOP WIDTH HEIGHT) ...) of welcome page buttons.")

(defvar-local lispm-desktop-genera--welcome-cursor-xy nil
  "Buffer-local `(X . Y)' pixel position of the `Command: █' prompt cursor
in the last rendered welcome SVG canvas, used to slice the canvas so
Emacs's window `phys_cursor' and macOS `firstRectForCharacterRange:' IME
candidate box align with the inline `Command: █' prompt.")

(defvar lispm-desktop-genera--listener-input ""
  "Current live input string typed at `Command: █' on `Dynamic Lisp Listener 1'.")

(defvar lispm-desktop-genera--listener-output "Ready."
  "Last output or status line shown above `Command: █' on the Listener.")

(defvar lispm-desktop-genera--listener-history nil
  "History of commands evaluated on `Dynamic Lisp Listener 1'.")

(defvar lispm-desktop-genera--listener-history-index nil
  "Current history index while browsing `lispm-desktop-genera--listener-history'.")

(declare-function lispm-desktop-editor--render-splash "lispm-desktop-editor"
                  (&optional window force))
(declare-function lispm-bar-ready-p "lispm-bar" ())
(declare-function lispm-bar-ask "lispm-bar" (request &optional text))
(declare-function lispm-bar--reply-text "lispm-bar" (agent))
(declare-function lispm-bar--question "lispm-bar" (agent))
(declare-function lispm-bar--activity "lispm-bar" (agent))
(declare-function lispm-bar-asked-state "lispm-bar-core" (agent))
(declare-function lispm-system-agent "lispm-bar" ())
(declare-function lispm-system-agent-p "lispm-bar" (agent))
(declare-function lispm-awaiting "lispm-runtime" (agent))
(declare-function lispm-approve-for "lispm-approval" (agent &optional id))
(declare-function lispm-deny-for "lispm-approval" (agent reason &optional id))
(declare-function lispm-agent-pending "lispm-core" (agent))
(declare-function lispm-agent-turn "lispm-core" (agent))
(declare-function lispm-asked-condition "lispm-conditions" (agent))
(declare-function lispm-agent-busy-p "lispm-core" (agent))
(declare-function lispm-agent-working-p "lispm-core" (agent))
(declare-function lispm-abort "lispm-runtime" (agent))
(defvar lispm-bar-asked)
(defvar lispm-bar-entrypoint nil)
(defvar lispm-state-change-functions)
(defvar lispm-response-delta-functions)
(defvar ns-working-text nil)
(defvar ns-working-overlay nil)
(defvar vertico-preselect)
(defvar vertico-sort-function)

(defvar lispm-desktop-genera--listener-ai-active nil
  "Non-nil while `Dynamic Lisp Listener 1' displays an active LispM AI reply.")

(defvar lispm-desktop-genera--listener-working-text nil
  "Current CJK/IME preedit (`ns-working-text') being composed at `Command: █'.")

(defvar lispm-desktop-genera--listener-timer nil
  "Debounce timer refreshing `Dynamic Lisp Listener 1' during AI streaming.")

(declare-function lispm-desktop-agent-enabled-p "lispm-desktop" ())
(defun lispm-desktop-genera-agent-ready-p ()
  "Return non-nil when LispM's system agent has a configured model backend."
  (and (or (not (fboundp 'lispm-desktop-agent-enabled-p))
           (lispm-desktop-agent-enabled-p))
       (or (featurep 'lispm-bar) (require 'lispm-bar nil t))
       (fboundp 'lispm-bar-ready-p)
       (ignore-errors (lispm-bar-ready-p))))

(defvar lispm-desktop-genera--input-timer nil
  "The single pending redraw for a burst of Listener input.")

(defvar lispm-desktop-genera--mirror-timer nil
  "Idle update of the desktop behind a busy editor.")

(defun lispm-desktop-genera--draw-desktop-listener ()
  "Synchronize the desktop once after a burst or on activation."
  (when (timerp lispm-desktop-genera--mirror-timer)
    (cancel-timer lispm-desktop-genera--mirror-timer)
    (setq lispm-desktop-genera--mirror-timer nil))
  (when-let* ((buf (get-buffer lispm-desktop-buffer-name))
              (win (get-buffer-window buf t)))
    (with-current-buffer buf
      (when (lispm-desktop-genera--listener-surface-p)
        (unless (lispm-desktop-genera--update-listener-row win)
          (force-mode-line-update)
          (lispm-desktop--render win))))))

(defun lispm-desktop-genera--sync-desktop-listener (&optional app)
  "Flush deferred Listener drawing on activation or when APP becomes the desktop."
  (when (and (or (null app) (eq app 'desktop))
             (or lispm-desktop-genera--mirror-timer lispm-desktop-genera--input-timer))
    (lispm-desktop-genera--draw-desktop-listener)))

(add-hook 'lispm-desktop-activate-hook #'lispm-desktop-genera--sync-desktop-listener)
;; Clicking the desktop behind a floating editor skips the activation hook.
(add-hook 'lispm-desktop-apps-frontmost-functions #'lispm-desktop-genera--sync-desktop-listener)

(defun lispm-desktop-genera--refresh-listener ()
  "Update the foreground Listener now, deferring the desktop behind it."
  (when (timerp lispm-desktop-genera--input-timer)
    (cancel-timer lispm-desktop-genera--input-timer)
    (setq lispm-desktop-genera--input-timer nil))
  (let ((desktop (get-buffer lispm-desktop-buffer-name)))
    (when (and desktop (get-buffer-window desktop t))
      (if (eq (window-buffer (selected-window)) desktop)
          (lispm-desktop-genera--draw-desktop-listener)
        ;; Input methods and programmatic edits need not reset Emacs idle time.
        (when (timerp lispm-desktop-genera--mirror-timer)
          (cancel-timer lispm-desktop-genera--mirror-timer))
        (setq lispm-desktop-genera--mirror-timer
              (run-at-time 0.4 nil #'lispm-desktop-genera--draw-desktop-listener)))))
  (when (fboundp 'lispm-desktop-editor--render-splash)
    (lispm-desktop-editor--render-splash)))

(defun lispm-desktop-genera--request-input-refresh ()
  "Coalesce queued keystrokes and IME updates into one redraw."
  (if (input-pending-p)
      (unless lispm-desktop-genera--input-timer
        (setq lispm-desktop-genera--input-timer
              (run-at-time 0 nil #'lispm-desktop-genera--refresh-listener)))
    (lispm-desktop-genera--refresh-listener)))

(defvar lispm-desktop-genera--listener-request nil
  "The bar request submitted by this Listener, compared by identity.")

(defvar lispm-desktop-genera--approval nil
  "Snapshot of the current question, including the exact call awaiting consent.")

(defun lispm-desktop-genera--running-agent ()
  "Return the system agent only while it works on this Listener's request."
  (when-let* ((asked (bound-and-true-p lispm-bar-asked))
              ((and lispm-desktop-genera--listener-ai-active
                    (eq asked lispm-desktop-genera--listener-request)
                    (cdr asked) (fboundp 'lispm-system-agent)
                    (fboundp 'lispm-bar-asked-state)))
              (agent (lispm-system-agent)))
    (and (eq (lispm-bar-asked-state agent) 'working) agent)))

(defun lispm-desktop-genera--end-request (output)
  "Detach from the last request and show OUTPUT without touching the agent."
  (setq lispm-desktop-genera--listener-ai-active nil
        lispm-desktop-genera--listener-request nil
        lispm-desktop-genera--approval nil
        lispm-desktop-genera--listener-output output))

(defun lispm-desktop-genera--pending-approval ()
  "Identify the question for the Listener's own running turn.
A nested call can ask twice under one ID, even with identical wording."
  (when-let* ((agent (lispm-desktop-genera--running-agent))
              ((and (fboundp 'lispm-awaiting) (fboundp 'lispm-bar--question)))
              (question (lispm-bar--question agent))
              (target (car (lispm-awaiting agent)))
              ((or (consp target) (fboundp 'lispm-agent-pending)))
              (call (if (consp target) target
                      (gethash target (lispm-agent-pending agent))))
              ((or (consp target) (null (plist-get call :turn))
                   (equal (plist-get call :turn) (lispm-agent-turn agent))))
              ((not (string-blank-p question))))
    (list :agent agent :turn (lispm-agent-turn agent) :request lispm-desktop-genera--listener-request
          :id (unless (consp target) target) :call call
          :asking (or (lispm-asked-condition agent) (plist-get call :asking))
          :text (string-trim-right (substring-no-properties question)))))

(defun lispm-desktop-genera--same-approval-p (snapshot)
  "Compare SNAPSHOT with the last question without traversing Agent objects."
  (and (eq (null snapshot) (null lispm-desktop-genera--approval))
       (cl-every (lambda (key) (eq (plist-get snapshot key)
                                    (plist-get lispm-desktop-genera--approval key)))
                 '(:agent :turn :request :call :asking))
       (equal (plist-get snapshot :id) (plist-get lispm-desktop-genera--approval :id))
       (equal (plist-get snapshot :text) (plist-get lispm-desktop-genera--approval :text))))

(defun lispm-desktop-genera--approval-token ()
  "Return a unique redisplay key only while showing the actual question."
  (when (eq lispm-desktop-genera--listener-output
            (plist-get lispm-desktop-genera--approval :text))
    (plist-get lispm-desktop-genera--approval :token)))

(defun lispm-desktop-genera--format-ai-output ()
  "Format the active `lispm-system-agent' turn for `Dynamic Lisp Listener 1'."
  (when (and lispm-desktop-genera--listener-ai-active
             (bound-and-true-p lispm-bar-asked)
             (eq lispm-bar-asked lispm-desktop-genera--listener-request)
             (fboundp 'lispm-system-agent))
    (let* ((agent (lispm-system-agent))
           (asked lispm-bar-asked)
           (state (and (fboundp 'lispm-bar-asked-state)
                       (lispm-bar-asked-state agent)))
           (reply (and (fboundp 'lispm-bar--reply-text)
                       (lispm-bar--reply-text agent)))
           (activity (and (fboundp 'lispm-bar--activity)
                          (lispm-bar--activity agent))))
      (string-trim-right
       (concat "λ " (car asked) "\n"
               (when (eq state 'queued)
                 "  ⎿  queued; sent when the agent is free\n")
               (when (and (stringp reply) (not (string-blank-p reply)))
                 (let ((lines (split-string
                               (substring-no-properties (string-trim reply))
                               "\n")))
                   (concat "⏺ " (car lines)
                           (if (cdr lines)
                               (concat "\n"
                                       (mapconcat (lambda (l) (concat "  " l))
                                                  (cdr lines) "\n"))
                             "")
                           "\n")))
               (when (and (stringp activity) (not (string-blank-p activity)))
                 (concat (string-trim-right (substring-no-properties activity)) "\n")))))))

(defun lispm-desktop-genera--sync-ai-output ()
  "Sync `lispm-desktop-genera--listener-output' from the system agent and redraw."
  (setq lispm-desktop-genera--listener-timer nil)
  (when (and lispm-desktop-genera--listener-ai-active lispm-desktop-genera--listener-request)
    (if (not (eq lispm-desktop-genera--listener-request (bound-and-true-p lispm-bar-asked)))
        (progn
          (lispm-desktop-genera--end-request "Ready.")
          (lispm-desktop-genera--refresh-listener))
      (let* ((approval (lispm-desktop-genera--pending-approval))
             ;; Give consent the whole output area, ahead of even a long request.
             (formatted (or (plist-get approval :text)
                            (lispm-desktop-genera--format-ai-output))))
        (unless (and (lispm-desktop-genera--same-approval-p approval)
                     (equal formatted lispm-desktop-genera--listener-output))
          (setq lispm-desktop-genera--approval
                (and approval (plist-put approval :token (make-symbol "question")))
                lispm-desktop-genera--listener-output (or formatted "Ready."))
          (lispm-desktop-genera--refresh-listener))))))

(defun lispm-desktop-genera--on-agent-state (agent)
  "Update `Dynamic Lisp Listener 1' immediately when LispM's state changes."
  (when (and lispm-desktop-genera--listener-ai-active
             (fboundp 'lispm-system-agent-p)
             (lispm-system-agent-p agent))
    (when (timerp lispm-desktop-genera--listener-timer)
      (cancel-timer lispm-desktop-genera--listener-timer)
      (setq lispm-desktop-genera--listener-timer nil))
    (lispm-desktop-genera--sync-ai-output)))

(defun lispm-desktop-genera--on-agent-delta (agent &rest _)
  "Schedule a throttled redraw of `Dynamic Lisp Listener 1' on streaming deltas."
  (when (and lispm-desktop-genera--listener-ai-active
             (fboundp 'lispm-system-agent-p)
             (lispm-system-agent-p agent))
    (if noninteractive
        (lispm-desktop-genera--sync-ai-output)
      (unless (timerp lispm-desktop-genera--listener-timer)
        (setq lispm-desktop-genera--listener-timer
              (run-at-time 0.04 nil #'lispm-desktop-genera--sync-ai-output))))))

(defun lispm-desktop-genera--ensure-agent-hooks ()
  "Attach Listener streaming hooks to LispM Agent when available."
  (when (boundp 'lispm-state-change-functions)
    (add-hook 'lispm-state-change-functions #'lispm-desktop-genera--on-agent-state))
  (when (boundp 'lispm-response-delta-functions)
    (add-hook 'lispm-response-delta-functions #'lispm-desktop-genera--on-agent-delta)))

(with-eval-after-load 'lispm-bar
  (lispm-desktop-genera--ensure-agent-hooks))

(provide 'lispm-desktop-genera-agent)
;;; lispm-desktop-genera-agent.el ends here
