;;; lispm-desktop-genera-listener.el --- Listener for Genera  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-genera.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-welcome)
(require 'lispm-desktop-surface)
(require 'lispm-desktop-genera-agent "genera/lispm-desktop-genera-agent")
(require 'lispm-desktop-genera-welcome "genera/lispm-desktop-genera-welcome")

(defvar lispm-desktop-genera--footer-height)
(defvar lispm-desktop-genera--listener-transcript)
(defvar lispm-desktop-genera--transcript-limit)
(defvar lispm-desktop-genera--last-command nil
  "Most recent command submitted in `Dynamic Lisp Listener 1'.")
(defvar lispm-desktop-editor--frame)
(declare-function lispm-desktop-genera-bury-window "lispm-desktop-genera" (&optional window))
(declare-function lispm-desktop-genera-kill-window "lispm-desktop-genera" (&optional window))
(declare-function lispm-desktop-genera--active-items "lispm-desktop-genera" (items))
(declare-function lispm-desktop-genera-window-operation-items "lispm-desktop-genera" (&optional window))
(declare-function lispm-desktop-editor-activate "lispm-desktop-editor" ())
(declare-function lispm-bar-ask "lispm-bar" (request &optional text))
(declare-function lispm-system-agent "lispm-bar" ())
(declare-function lispm-approve-for "lispm-approval" (agent &optional id))
(declare-function lispm-deny-for "lispm-approval" (agent reason &optional id))
(declare-function lispm-agent-busy-p "lispm-core" (agent))
(declare-function lispm-abort "lispm-runtime" (agent))
(defvar lispm-bar-asked)
(defvar vertico-preselect)
(defvar vertico-sort-function)

(defun lispm-desktop-genera--dedup-items (items)
  "Return menu ITEMS with duplicate `:label' entries and extra separators removed."
  (let ((seen nil)
        (out nil))
    (dolist (item items)
      (cond ((eq item 'separator)
             (when (and out (not (eq (car out) 'separator)))
               (push 'separator out)))
            ((consp item)
             (let ((label (plist-get item :label)))
               (unless (and (stringp label) (member label seen))
                 (when (stringp label)
                   (push label seen))
                 (push item out))))))
    (when (eq (car out) 'separator)
      (pop out))
    (nreverse out)))

(defun lispm-desktop-genera-open-window-items ()
  "Return menu items for live floating windows (visible or buried) on screen."
  (let* ((screen (lispm-desktop-apps-screen))
         (frames (seq-uniq (append (lispm-desktop-apps-windows-in-order screen)
                                   (lispm-desktop-apps-windows screen)))))
    (seq-keep
     (lambda (frame)
       (when (frame-live-p frame)
         (list :label (or (frame-parameter frame 'name)
                          (when-let* ((app (frame-parameter frame 'lispm-desktop-app)))
                            (lispm-desktop-apps-name app))
                          "Window")
               :checked (and (frame-visible-p frame) (eq frame (selected-frame)))
               :action (lambda ()
                         (if (and (bound-and-true-p lispm-desktop-editor--frame)
                                  (eq frame lispm-desktop-editor--frame)
                                  (fboundp 'lispm-desktop-editor-activate))
                             (progn
                               (lispm-desktop-editor-activate)
                               (lispm-desktop-platinum-raise-window frame))
                           (lispm-desktop-platinum-show-window frame)
                           (lispm-desktop-platinum-raise-window frame)
                           (select-frame-set-input-focus frame)
                           (when-let* ((app (frame-parameter frame 'lispm-desktop-app)))
                             (lispm-desktop-apps-set-frontmost app)))))))
     frames)))

(defun lispm-desktop-genera-select-items ()
  "Return `Select' menu items derived from LispM's declarative UI registries:
open windows, running/available applications and modes
\(`lispm-desktop-apps-application-items'), and desktop entrypoints
\(`lispm-desktop-entry-items')."
  (let ((windows (lispm-desktop-genera-open-window-items))
        (apps (and (fboundp 'lispm-desktop-apps-application-items)
                   (lispm-desktop-apps-application-items)))
        (entries (and (fboundp 'lispm-desktop-entry-items)
                      (lispm-desktop-entry-items))))
    (lispm-desktop-genera--dedup-items
     (append windows
             (when (and windows (or apps entries)) '(separator))
             apps
             (when (and apps entries) '(separator))
             entries))))

(defun lispm-desktop-genera-create-window (action &optional sweep)
  "Create or open a window by running ACTION, placing it at SWEEP.
When SWEEP is t, let the user sweep or click its place on screen first
via `lispm-desktop-platinum-sweep-outline'; when SWEEP is a geometry list
\(LEFT TOP WIDTH HEIGHT), apply it directly."
  (let ((place (if (eq sweep t)
                   (lispm-desktop-platinum-sweep-outline (lispm-desktop-apps-screen))
                 sweep)))
    (unless (eq place 'cancel)
      (when (and (frame-live-p (selected-frame))
                 (frame-parameter (selected-frame) 'lispm-desktop-app-window))
        (let ((screen (lispm-desktop-apps-screen)))
          (when (frame-live-p screen)
            (select-frame screen 'norecord))))
      (if (commandp action)
          (call-interactively action)
        (when (functionp action)
          (funcall action)))
      (when (consp place)
        (let* ((screen (lispm-desktop-apps-screen))
               (frame (or (and (frame-live-p (selected-frame))
                               (frame-parameter (selected-frame) 'lispm-desktop-window)
                               (selected-frame))
                          (car (lispm-desktop-apps-windows-in-order screen)))))
          (when frame
            (lispm-desktop-apps-apply-window-geometry frame place)))))))

(defun lispm-desktop-genera--wrap-create-items (items &optional sweep)
  "Wrap menu ITEMS so every `:action' creates/places its window with SWEEP."
  (mapcar
   (lambda (item)
     (if (not (consp item))
         item
       (let ((copy (copy-sequence item))
             (action (plist-get item :action))
             (submenu (plist-get item :submenu)))
         (when action
           (plist-put copy :action
                      (lambda ()
                        (lispm-desktop-genera-create-window action sweep))))
         (when submenu
           (plist-put copy :submenu
                      (lambda ()
                        (lispm-desktop-genera--wrap-create-items
                         (if (functionp submenu) (funcall submenu) submenu)
                         sweep))))
         copy)))
   items))

(defun lispm-desktop-genera-create-items (&optional sweep)
  "Return `Create' menu items derived from LispM's declarative UI registries:
desktop entrypoints (`lispm-desktop-entry-items') and launcher items
\(`lispm-desktop-lambda-items'), wrapped with
`lispm-desktop-genera-create-window'."
  (let ((entries (and (fboundp 'lispm-desktop-entry-items)
                      (lispm-desktop-entry-items)))
        (lambda-items (and (fboundp 'lispm-desktop-lambda-items)
                           (lispm-desktop-lambda-items))))
    (lispm-desktop-genera--wrap-create-items
     (lispm-desktop-genera--dedup-items
      (append entries
              (when (and entries lambda-items) '(separator))
              lambda-items))
     sweep)))

(defun lispm-desktop-genera-app-menu-items ()
  "Return submenus for the frontmost application's declarative `:menus'."
  (when (fboundp 'lispm-desktop-apps-menus)
    (let ((app (and (fboundp 'lispm-desktop-apps-frontmost)
                    (lispm-desktop-apps-frontmost))))
      (lispm-desktop-genera--active-items
       (seq-keep
        (pcase-lambda (`(,key ,title ,items-fn))
          (unless (and (eq app 'desktop)
                       (memq key '(lispm-desktop-menu-view
                                   lispm-desktop-menu-special)))
            (list :label title :submenu items-fn)))
        (lispm-desktop-apps-menus))))))

(defun lispm-desktop-genera-system-items (&optional window)
  "Return LispM's Genera System Menu items for WINDOW, derived declaratively
from `Select', `Create', the frontmost application's menus, window operations,
Command Processor and system power commands."
  (let* ((window (if (window-live-p window) window (selected-window)))
         (frame (window-frame window))
         (floating (and (frame-live-p frame)
                        (frame-parameter frame 'lispm-desktop-window)))
         (closable (and (not (equal (buffer-name (window-buffer window))
                                    lispm-desktop-buffer-name))
                        (or floating (window-combined-p window))))
         (select-items (unless closable (lispm-desktop-genera-select-items)))
         (app-menus (lispm-desktop-genera-app-menu-items))
         (special (and (fboundp 'lispm-desktop--special-items)
                       (lispm-desktop--special-items))))
    (lispm-desktop-genera--active-items
     (append
      (list (list :label "Select"
                  :submenu #'lispm-desktop-genera-select-items)
            (list :label "Create"
                  :submenu (lambda () (lispm-desktop-genera-create-items t)))
            (list :label "Window Operations"
                  :submenu (lambda () (lispm-desktop-genera-window-operation-items window))))
      (when closable
        (list 'separator
              (list :label "Bury"
                    :action (lambda () (lispm-desktop-genera-bury-window window)))
              (list :label "Kill"
                    :action (lambda () (lispm-desktop-genera-kill-window window)))))
      (when app-menus
        (cons 'separator app-menus))
      (when (and select-items (not closable))
        (cons 'separator select-items))
      (list 'separator
            (list :label "Command Processor (Command:)…"
                  :action #'lispm-desktop-genera-command)
            (list :label "Refresh"
                  :action #'redraw-display))
      (when special
        (cons 'separator special))))))

(defun lispm-desktop-genera--flatten-menu-items (items &optional prefix)
  "Flatten menu ITEMS into ((COMMAND-NAME . ACTION) ...) with optional PREFIX."
  (let ((acc nil))
    (dolist (item items)
      (when (consp item)
        (let* ((label (plist-get item :label))
               (name (if (and prefix label) (concat prefix label) label))
               (action (plist-get item :action))
               (submenu (plist-get item :submenu)))
          (when (and (stringp name) action)
            (push (cons name action) acc))
          (when (and (stringp label) submenu)
            (let ((sub (ignore-errors
                         (if (functionp submenu) (funcall submenu) submenu))))
              (dolist (entry (lispm-desktop-genera--flatten-menu-items
                              sub (concat (or prefix "") label ": ")))
                (push entry acc)))))))
    (nreverse acc)))

(defun lispm-desktop-genera--workstation-help ()
  "Return version, location and configuration details for Help Commands."
  (string-join
   (list (format "%-16s%-9s  %s" "LispM Desktop" (lispm-desktop-genera--desktop-version)
                 (abbreviate-file-name lispm-desktop-directory))
         (format "%-16s%-9s  %s" "GNU Emacs" emacs-version system-configuration)
         ""
         (concat (lispm-desktop-tr "Control Panels") "  →  "
                 (string-join (list (lispm-desktop-tr "Appearance")
                                    (lispm-desktop-tr "Language")
                                    (lispm-desktop-tr "Security")
                                    (lispm-desktop-tr "Agents")
                                    (lispm-desktop-tr "Sandbox")) " · "))
         (concat "C-c a  " (lispm-desktop-tr "Agents")
                 "    C-h ?  " (lispm-desktop-tr "Help")))
   "\n"))

(defun lispm-desktop-genera--command-entries ()
  "Return an alist of names and actions for `lispm-desktop-genera-command'.
Include the declarative `Select', `Create', application and special menus."
  (let ((select (lispm-desktop-genera--flatten-menu-items
                 (lispm-desktop-genera-select-items) "Select "))
        (direct (lispm-desktop-genera--flatten-menu-items
                 (lispm-desktop-genera-select-items)))
        (create (lispm-desktop-genera--flatten-menu-items
                 (lispm-desktop-genera-create-items nil) "Create "))
        (special (and (fboundp 'lispm-desktop--special-items)
                      (lispm-desktop-genera--flatten-menu-items
                       (lispm-desktop--special-items)))))
    (append
     (list (cons "Help Commands"
                 (lambda ()
                   (let ((msg (format "Commands: %s, %s."
                                      (string-join
                                       (append '("Show System" "Refresh Screen" "Clear")
                                               (mapcar #'car select))
                                       ", ")
                                      (if (lispm-desktop-genera-agent-ready-p)
                                          "any Lisp form (...), or ask LispM"
                                        "or any Lisp form"))))
                     (setq lispm-desktop-genera--listener-ai-active nil
                           lispm-desktop-genera--listener-output
                           (concat msg "\n\n" (lispm-desktop-genera--workstation-help)))
                     (lispm-desktop-genera--refresh-listener)
                     (message "%s" msg))))
           (cons "Show System"
                 (lambda ()
                   (let ((msg (format "LispM Desktop on %s — GNU Emacs %s (%s)."
                                      (or (system-name) "LISPM-HOST")
                                      emacs-version system-configuration)))
                     (setq lispm-desktop-genera--listener-ai-active nil
                           lispm-desktop-genera--listener-output msg)
                     (lispm-desktop-genera--refresh-listener)
                     (message "%s" msg))))
           (cons "Refresh Screen"
                 (lambda ()
                   (setq lispm-desktop-genera--listener-ai-active nil
                         lispm-desktop-genera--listener-output "Ready.")
                   (lispm-desktop-genera--refresh-listener)
                   (redraw-display)))
           (cons "Clear"
                 (lambda ()
                   (setq lispm-desktop-genera--listener-ai-active nil
                         lispm-desktop-genera--listener-input ""
                         lispm-desktop-genera--listener-output "Ready.")
                   (lispm-desktop-genera--refresh-listener))))
     select create special direct)))

(defun lispm-desktop-genera--match-command (cmd entries &optional ai-ready)
  "Find an entry in ENTRIES matching CMD by exact or unique prefix match.
When AI-READY is non-nil, only exact matches or >= 5-char prefixes of explicit
Listener commands match so conversational prompts route to LispM."
  (let* ((unquoted (if (and (>= (length cmd) 2)
                            (string-prefix-p "\"" cmd)
                            (string-suffix-p "\"" cmd))
                       (substring cmd 1 -1)
                     cmd))
         (exact (seq-find (lambda (entry)
                            (or (string-equal-ignore-case cmd (car entry))
                                (string-equal-ignore-case unquoted (car entry))))
                          entries)))
    (or exact
        (when (and (not (string-prefix-p "(" cmd))
                   (not (string-empty-p unquoted))
                   (or (not ai-ready) (>= (length unquoted) 5)))
          (let ((prefixes (seq-filter
                           (lambda (entry)
                             (and (or (not ai-ready)
                                      (string-prefix-p "Help " (car entry))
                                      (string-prefix-p "Show " (car entry))
                                      (string-prefix-p "Refresh " (car entry))
                                      (string-prefix-p "Select " (car entry))
                                      (string-prefix-p "Create " (car entry)))
                                  (string-prefix-p (downcase unquoted)
                                                   (downcase (car entry)))))
                           entries)))
            (when (= (length prefixes) 1)
              (car prefixes)))))))

(defun lispm-desktop-genera--archive-current-turn ()
  "Append the previous command and its output to the scrollable transcript."
  (when (and (stringp lispm-desktop-genera--last-command)
             (not (string-empty-p lispm-desktop-genera--last-command))
             (stringp lispm-desktop-genera--listener-output)
             (not (equal lispm-desktop-genera--listener-output "Ready.")))
    (let* ((next (append lispm-desktop-genera--listener-transcript
                         (list (cons lispm-desktop-genera--last-command
                                     lispm-desktop-genera--listener-output))))
           (excess (- (length next) lispm-desktop-genera--transcript-limit)))
      (setq lispm-desktop-genera--listener-transcript
            (if (> excess 0) (nthcdr excess next) next)))))

(defun lispm-desktop-genera-listener-clear ()
  "Clear the scrollable root Listener transcript and reset its prompt."
  (interactive)
  (setq lispm-desktop-genera--listener-transcript nil
        lispm-desktop-genera--last-command nil
        lispm-desktop-genera--listener-ai-active nil
        lispm-desktop-genera--listener-input ""
        lispm-desktop-genera--listener-working-text nil
        lispm-desktop-genera--listener-output "Ready.")
  (lispm-desktop-genera--refresh-listener))

(defun lispm-desktop-genera--eval-lisp (cmd)
  "Evaluate Emacs Lisp form CMD and display its result on the Listener."
  (setq lispm-desktop-genera--listener-ai-active nil)
  (condition-case err
      (let* ((val (eval (car (read-from-string cmd)) t))
             (out (format "%s => %S" cmd val)))
        (setq lispm-desktop-genera--listener-output out)
        (lispm-desktop-genera--refresh-listener)
        (message "=> %S" val))
    (error
     (let ((msg (format "Command Processor error: %s"
                        (error-message-string err))))
       (setq lispm-desktop-genera--listener-output msg)
       (lispm-desktop-genera--refresh-listener)
       (message "%s" msg)))))

(defun lispm-desktop-genera--ask-agent (cmd)
  "Send CMD to LispM's system agent and stream its reply on the Listener."
  (lispm-desktop-genera--ensure-agent-hooks)
  (setq lispm-desktop-genera--listener-ai-active t
        lispm-desktop-genera--listener-request nil
        lispm-desktop-genera--approval nil
        lispm-bar-entrypoint 'genera-listener)
  (lispm-bar-ask cmd cmd)
  (setq lispm-desktop-genera--listener-request (bound-and-true-p lispm-bar-asked))
  (lispm-desktop-genera--sync-ai-output))

(defun lispm-desktop-genera-command (input)
  "Execute a LispM Command Processor INPUT from `Dynamic Lisp Listener 1'.
Built-in Genera commands match first; explicit `(...)' S-expressions evaluate
locally as Emacs Lisp; when LispM's system agent is configured, remaining
inputs are answered by AI inline on the Listener, falling back to Emacs Lisp
evaluation when no agent is configured."
  (interactive
   (if (not (string-empty-p (string-trim (concat (or lispm-desktop-genera--listener-input "")
                                                 (or lispm-desktop-genera--listener-working-text "")))))
       (prog1 (list (concat (or lispm-desktop-genera--listener-input "")
                            (or lispm-desktop-genera--listener-working-text "")))
         (setq lispm-desktop-genera--listener-input ""
               lispm-desktop-genera--listener-working-text nil
               lispm-desktop-genera--listener-history-index nil))
     (let ((entries (lispm-desktop-genera--command-entries)))
       (dlet ((vertico-preselect 'prompt)
              (vertico-sort-function nil))
         (list (completing-read
                (if (lispm-desktop-genera-agent-ready-p)
                    "Command (or ask LispM): "
                  "Command: ")
                (mapcar #'car entries) nil nil nil
                'lispm-desktop-genera--listener-history))))))
  (let* ((cmd (string-trim (or input "")))
         (ai-ready (lispm-desktop-genera-agent-ready-p))
         (entries (lispm-desktop-genera--command-entries))
         (match (lispm-desktop-genera--match-command cmd entries ai-ready)))
    (setq lispm-desktop-genera--listener-input ""
          lispm-desktop-genera--listener-working-text nil
          lispm-desktop-genera--listener-history-index nil)
    (unless (string-empty-p cmd)
      (setq lispm-desktop-genera--listener-history
            (cons cmd (delete cmd lispm-desktop-genera--listener-history))))
    (cond
     ((string-empty-p cmd)
      (funcall (cdr (assoc "Help Commands" entries))))
     ((string-equal-ignore-case cmd "clear")
      (lispm-desktop-genera-listener-clear))
     (match
      (let ((action (cdr match)))
        (lispm-desktop-genera--archive-current-turn)
        (setq lispm-desktop-genera--last-command cmd
              lispm-desktop-genera--listener-ai-active nil
              lispm-desktop-genera--listener-output
              (format "%s — Done." (car match)))
        (lispm-desktop-genera--refresh-listener)
        (if (commandp action)
            (call-interactively action)
          (funcall action))))
     ((string-prefix-p "(" cmd)
      (lispm-desktop-genera--archive-current-turn)
      (setq lispm-desktop-genera--last-command cmd)
      (lispm-desktop-genera--eval-lisp cmd))
     (ai-ready
      (lispm-desktop-genera--archive-current-turn)
      (setq lispm-desktop-genera--last-command cmd)
      (lispm-desktop-genera--ask-agent cmd))
     (t
      (lispm-desktop-genera--archive-current-turn)
      (setq lispm-desktop-genera--last-command cmd)
      (lispm-desktop-genera--eval-lisp cmd)))))

(defun lispm-desktop-genera--visible-approval-p ()
  "Only the fully drawn question in the selected window can consume y/n."
  (when-let* ((token (lispm-desktop-genera--approval-token))
              ((eq (current-buffer) (window-buffer)))
              ((zerop (window-hscroll)))
              (start (text-property-any (point-min) (point-max) 'lispm-listener-approval token))
              (end (text-property-any start (point-max) 'lispm-desktop-welcome-cursor t)))
    ;; Two windows can show the same buffer.  A cropped line still counts
    ;; as visible, so measure the full text (including the left margin)
    ;; or the canvas slice against the window receiving the keystroke.
    (and (pos-visible-in-window-p start) (pos-visible-in-window-p end)
         (<= (or (get-text-property start 'lispm-listener-approval-pixels)
                 (save-excursion
                   (goto-char start)
                   (car (window-text-pixel-size nil (line-beginning-position) end t))))
             (window-body-width nil t)))))

(defun lispm-desktop-genera--listener-answer-approval (yes)
  "Answer only the visible, still-current Listener question with YES or no."
  (when (and lispm-desktop-genera--listener-ai-active
             (string-empty-p (or lispm-desktop-genera--listener-input ""))
             (string-empty-p (or lispm-desktop-genera--listener-working-text ""))
             (lispm-desktop-genera--visible-approval-p)
             (lispm-desktop-genera--same-approval-p
              (lispm-desktop-genera--pending-approval)))
    (let ((agent (plist-get lispm-desktop-genera--approval :agent))
          (id (plist-get lispm-desktop-genera--approval :id)))
      (if yes (lispm-approve-for agent id) (lispm-deny-for agent nil id)))
    (lispm-desktop-genera--sync-ai-output)
    t))

(defvar lispm-desktop-editor--splash-focused)

(defun lispm-desktop-genera--listener-surface-p (&optional buffer)
  "Return non-nil when BUFFER (default current) is a Listener SVG surface."
  (with-current-buffer (or buffer (current-buffer))
    (or (and (derived-mode-p 'lispm-desktop-mode)
             (null (lispm-desktop-icon-side)))
        (derived-mode-p 'lispm-desktop-editor-splash-mode))))

(defun lispm-desktop-genera--image-at-point-p (&optional buffer)
  "Return non-nil when character at point in BUFFER displays an image."
  (with-current-buffer (or buffer (current-buffer))
    (let ((disp (get-char-property (point) 'display)))
      (or (and (consp disp) (eq (car disp) 'image))
          (and (consp disp) (consp (car disp)) (eq (caar disp) 'image))
          (and (consp disp) (consp (cadr disp)) (eq (caadr disp) 'image))))))

(defun lispm-desktop-genera--canvas-strip (image x y width height)
  "Display the rectangle of IMAGE at X, Y with WIDTH and HEIGHT."
  (propertize " " 'display (list (list 'slice x y width height) image)
              'pointer 'arrow 'lispm-desktop-slice-offset (cons x y)))

(defun lispm-desktop-genera--insert-listener-row (image width height y)
  "Insert IMAGE of WIDTH by HEIGHT, reserving a native input row at Y.
Keep the double frame and hatch pattern along both sides of the row."
  (let* ((edge 30)
         (right (- width edge))
         ;; Leave room below the baseline for the native font's descent.
         (side (cons 'image (plist-put (copy-sequence (cdr image)) :ascent 'center)))
         (row-height (max 20 (frame-char-height)))
         (bottom (+ y row-height))
         (columns (/ (- right edge) (frame-char-width)))
         (break (propertize "\n" 'line-height t)))
    (insert (propertize (lispm-desktop-genera--canvas-strip image 0 0 width y)
                        'lispm-listener-approval-pixels width
                        'lispm-listener-approval
                        (unless lispm-desktop-genera--welcome-output-truncated-p
                          (lispm-desktop-genera--approval-token))
                        'lispm-desktop-listener-output lispm-desktop-genera--listener-output
                        'lispm-desktop-listener-columns columns)
            break
            (lispm-desktop-genera--canvas-strip side 0 y edge row-height)
            (lispm-desktop-genera--welcome-input columns (/ 560 (frame-char-width)))
            (propertize " " 'display `(space :align-to (,right))
                        'lispm-desktop-listener-end t)
            (lispm-desktop-genera--canvas-strip side right y edge row-height)
            break
            (lispm-desktop-genera--canvas-strip image 0 bottom width (- height bottom)))
    (text-property-any (point-min) (point-max) 'lispm-desktop-welcome-cursor t)))

(defun lispm-desktop-genera--update-native-prompt (win)
  "Update the `Command: █' line in place in WIN on the root Listener."
  (when-let* (((get-text-property (point-min) 'lispm-desktop-native-root))
              (width (get-text-property (point-min) 'lispm-desktop-listener-width))
              ((eql width (max 1 (window-body-width win))))
              (cols (get-text-property (point-min) 'lispm-desktop-listener-columns))
              ((eq (lispm-desktop-genera--approval-token)
                   (get-text-property (point-min) 'lispm-listener-approval)))
              ((equal lispm-desktop-genera--listener-output
                      (get-text-property (point-min) 'lispm-desktop-listener-output)))
              ((equal lispm-desktop-genera--listener-transcript
                      (get-text-property (point-min) 'lispm-desktop-listener-transcript)))
              (cursor (text-property-any (point-min) (point-max) 'lispm-desktop-welcome-cursor t)))
    (let ((inhibit-read-only t))
      (goto-char cursor)
      (delete-region (line-beginning-position) (line-end-position))
      (insert (lispm-desktop-genera--welcome-input width cols))
      (goto-char (text-property-any (line-beginning-position) (line-end-position)
                                    'lispm-desktop-welcome-cursor t))
      (set-window-point win (point))
      t)))

(defun lispm-desktop-genera--update-listener-row (win)
  "Update just the command in WIN when the existing canvas or root text is valid."
  (or (lispm-desktop-genera--update-native-prompt win)
      (when-let* ((columns (get-text-property (point-min) 'lispm-desktop-listener-columns))
                  ((eq (lispm-desktop-genera--approval-token)
                       (get-text-property (point-min) 'lispm-listener-approval)))
                  ((equal lispm-desktop-genera--listener-output
                          (get-text-property (point-min) 'lispm-desktop-listener-output)))
                  (end (text-property-any (point-min) (point-max) 'lispm-desktop-listener-end t)))
        (let ((inhibit-read-only t))
          (goto-char end)
          ;; The left edge occupies exactly one character before the prompt.
          (delete-region (1+ (line-beginning-position)) end)
          (insert (lispm-desktop-genera--welcome-input columns (/ 560 (frame-char-width))))
          (goto-char (text-property-any (point-min) (point-max) 'lispm-desktop-welcome-cursor t))
          (set-window-point win (point))
          t))))

(defun lispm-desktop-genera-insert-canvas (image width height &optional cursor-xy native)
  "Insert full-window SVG IMAGE of WIDTH by HEIGHT into the current buffer.
If NATIVE, reserve a command row on the desktop when possible.
Otherwise, when CURSOR-XY is `(CX . CY)' inside the canvas, split IMAGE
into three slices of the same IMAGE spec — top (`0..CY'), bottom-left
\(`0..CX'), and bottom-right (`CX..WIDTH') — and return the buffer position
of the bottom-right slice (`4').  Placing window point on that slice sets
Emacs's `win->phys_cursor' to `(CX, CY)', so macOS `firstRectForCharacterRange:'
positions the IME candidate window directly under `Command: █'."
  (pcase cursor-xy
    ((and `(,_ . ,cy)
          (guard (and native (integerp width) (integerp height)
                      (integerp cy) (> cy 0) (>= width 160)
                      ;; Preserve the bottom label, scroll bar and documentation.
                      (<= (+ cy (max 20 (frame-char-height)))
                          (- height lispm-desktop-genera--footer-height)))))
     (lispm-desktop-genera--insert-listener-row image width height cy))
    ((and `(,cx . ,cy)
          (guard (and (integerp width) (integerp height)
                      (integerp cx) (integerp cy)
                      (> cx 0) (< cx width)
                      (> cy 0) (< cy height))))
     (let ((h-bot (- height cy))
           (w-right (- width cx)))
       (insert (propertize " "
                           'display (list (list 'slice 0 0 width cy) image)
                           'pointer 'arrow
                           'lispm-desktop-slice-offset (cons 0 0))
               (propertize "\n"
                           'line-height t
                           'pointer 'arrow)
               (propertize " "
                           'display (list (list 'slice 0 cy cx h-bot) image)
                           'pointer 'arrow
                           'lispm-desktop-slice-offset (cons 0 cy))
               (propertize " "
                           'display (list (list 'slice cx cy w-right h-bot) image)
                           'pointer 'arrow
                           'lispm-desktop-slice-offset (cons cx cy)
                           'lispm-desktop-cursor-anchor t))
       4))
    (_
     (insert (propertize " " 'display image 'pointer 'arrow))
     (point-min))))

(defun lispm-desktop-genera--clear-ns-working-overlay ()
  "Remove `ns-working-overlay' if present without clobbering `ns-working-text'."
  (when (boundp 'ns-working-overlay)
    (cond
     ((and (overlayp ns-working-overlay)
           (overlay-buffer ns-working-overlay))
      (with-current-buffer (overlay-buffer ns-working-overlay)
        (overlay-put ns-working-overlay 'after-string nil)
        (delete-overlay ns-working-overlay)))
     ((and (integerp ns-working-overlay) (> ns-working-overlay 0))
      (let ((msg (current-message))
            message-log-max)
        (when (and (stringp msg) (>= (length msg) ns-working-overlay))
          (message "%s" (substring msg 0 (- (length msg) ns-working-overlay)))))))
    (setq ns-working-overlay nil)))

(defun lispm-desktop-genera--ns-put-working-text (orig-fn &rest args)
  "Render macOS IME working text inline on `Dynamic Lisp Listener 1'.
Prevent `ns-working-overlay' from shifting full-buffer SVG canvases,
falling back to ORIG-FN with ARGS on regular text buffers."
  (cond
   ((lispm-desktop-genera--listener-surface-p)
    (lispm-desktop-genera--clear-ns-working-overlay)
    (setq lispm-desktop-genera--listener-working-text
          (and (boundp 'ns-working-text)
               (stringp ns-working-text)
               (not (string-empty-p ns-working-text))
               ns-working-text))
    (when (and lispm-desktop-genera--listener-working-text
               (derived-mode-p 'lispm-desktop-editor-splash-mode))
      (setq lispm-desktop-editor--splash-focused nil))
    (lispm-desktop-genera--refresh-listener))
   ((lispm-desktop-genera--image-at-point-p)
    (lispm-desktop-genera--clear-ns-working-overlay)
    (when (fboundp 'ns-echo-working-text)
      (ns-echo-working-text)))
   (t
    (apply orig-fn args))))

(defun lispm-desktop-genera--ns-unput-working-text (orig-fn &rest args)
  "Clean up macOS IME preedit text on `Dynamic Lisp Listener 1'.
Clear `lispm-desktop-genera--listener-working-text' and `ns-working-overlay',
or call ORIG-FN with ARGS on regular text buffers."
  (if (or (lispm-desktop-genera--listener-surface-p)
          lispm-desktop-genera--listener-working-text)
      (progn
        (lispm-desktop-genera--clear-ns-working-overlay)
        (setq ns-working-text nil)
        (when lispm-desktop-genera--listener-working-text
          (setq lispm-desktop-genera--listener-working-text nil)
          (lispm-desktop-genera--request-input-refresh)))
    (apply orig-fn args)))

(when (fboundp 'ns-put-working-text)
  (advice-add 'ns-put-working-text :around #'lispm-desktop-genera--ns-put-working-text))
(when (fboundp 'ns-unput-working-text)
  (advice-add 'ns-unput-working-text :around #'lispm-desktop-genera--ns-unput-working-text))

(defun lispm-desktop-genera-listener-self-insert ()
  "Append the typed character to `Command: █' on `Dynamic Lisp Listener 1',
or answer an inline AI approval prompt with `y' or `n' when input is empty."
  (interactive)
  (when (characterp last-command-event)
    (unless (cond ((eq last-command-event ?y)
                   (lispm-desktop-genera--listener-answer-approval t))
                  ((eq last-command-event ?n)
                   (lispm-desktop-genera--listener-answer-approval nil)))
      (lispm-desktop-genera--clear-ns-working-overlay)
      (setq lispm-desktop-genera--listener-working-text nil
            lispm-desktop-genera--listener-input
            (concat lispm-desktop-genera--listener-input
                    (char-to-string last-command-event))
            lispm-desktop-genera--listener-history-index nil)
      (lispm-desktop-genera--request-input-refresh))))

(defun lispm-desktop-genera-listener-backspace ()
  "Delete the last character from `Command: █' on `Dynamic Lisp Listener 1'."
  (interactive)
  (cond
   ((and (stringp lispm-desktop-genera--listener-working-text)
         (> (length lispm-desktop-genera--listener-working-text) 0))
    (setq lispm-desktop-genera--listener-working-text
          (let ((s (substring lispm-desktop-genera--listener-working-text 0 -1)))
            (and (not (string-empty-p s)) s)))
    (lispm-desktop-genera--refresh-listener))
   ((> (length lispm-desktop-genera--listener-input) 0)
    (setq lispm-desktop-genera--listener-input
          (substring lispm-desktop-genera--listener-input 0 -1))
    (lispm-desktop-genera--refresh-listener))))

(defun lispm-desktop-genera-listener-kill-input ()
  "Clear the current input line at `Command: █' on `Dynamic Lisp Listener 1'."
  (interactive)
  (setq lispm-desktop-genera--listener-input ""
        lispm-desktop-genera--listener-working-text nil
        lispm-desktop-genera--listener-history-index nil)
  (lispm-desktop-genera--clear-ns-working-overlay)
  (lispm-desktop-genera--refresh-listener))

(defun lispm-desktop-genera-listener-abort ()
  "Abort input or a running AI turn at `Command: █' on the Listener."
  (interactive)
  (lispm-desktop-genera--clear-ns-working-overlay)
  (cond
   ((or (not (string-empty-p lispm-desktop-genera--listener-input))
        lispm-desktop-genera--listener-working-text)
    (setq lispm-desktop-genera--listener-input ""
          lispm-desktop-genera--listener-working-text nil
          lispm-desktop-genera--listener-history-index nil
          lispm-desktop-genera--listener-output "Aborted."))
   (t
    (if-let* ((agent (lispm-desktop-genera--running-agent))
              ((and (fboundp 'lispm-abort) (fboundp 'lispm-agent-busy-p)
                    (lispm-agent-busy-p agent))))
        (progn
          (lispm-desktop-genera--end-request "Interrupted.")
          (lispm-abort agent))
      (lispm-desktop-genera--end-request "Ready."))))
  (lispm-desktop-genera--refresh-listener))

(defun lispm-desktop-genera-listener-yank (&optional text)
  "Yank TEXT (or the latest kill or clipboard text) into `Command: █'."
  (interactive)
  (when-let* ((text (or text (ignore-errors (current-kill 0 t)))))
    (let ((line (car (split-string (substring-no-properties text) "[\r\n]+"))))
      (when (stringp line)
        (setq lispm-desktop-genera--listener-input
              (concat lispm-desktop-genera--listener-input line))
        (lispm-desktop-genera--refresh-listener)))))

(defvar lispm-desktop-editor--splash-focused)

(defun lispm-desktop-genera-listener-history-previous ()
  "Cycle to the previous command in `lispm-desktop-genera--listener-history'."
  (interactive)
  (when lispm-desktop-genera--listener-history
    (when (boundp 'lispm-desktop-editor--splash-focused)
      (setq lispm-desktop-editor--splash-focused nil))
    (let* ((len (length lispm-desktop-genera--listener-history))
           (idx (if (null lispm-desktop-genera--listener-history-index)
                    0
                  (min (1- len) (1+ lispm-desktop-genera--listener-history-index)))))
      (setq lispm-desktop-genera--listener-history-index idx
            lispm-desktop-genera--listener-input
            (nth idx lispm-desktop-genera--listener-history))
      (lispm-desktop-genera--refresh-listener))))

(defun lispm-desktop-genera-listener-history-next ()
  "Cycle to the next command in `lispm-desktop-genera--listener-history'."
  (interactive)
  (when lispm-desktop-genera--listener-history-index
    (when (boundp 'lispm-desktop-editor--splash-focused)
      (setq lispm-desktop-editor--splash-focused nil))
    (if (<= lispm-desktop-genera--listener-history-index 0)
        (setq lispm-desktop-genera--listener-history-index nil
              lispm-desktop-genera--listener-input "")
      (setq lispm-desktop-genera--listener-history-index
            (1- lispm-desktop-genera--listener-history-index)
            lispm-desktop-genera--listener-input
            (nth lispm-desktop-genera--listener-history-index
                 lispm-desktop-genera--listener-history)))
    (lispm-desktop-genera--refresh-listener)))

(defun lispm-desktop-genera-listener-complete ()
  "Complete the current input at `Command: █' on `Dynamic Lisp Listener 1'."
  (interactive)
  (let ((in (or lispm-desktop-genera--listener-input "")))
    (cond
     ((string-empty-p (string-trim in))
      (funcall (cdr (assoc "Help Commands" (lispm-desktop-genera--command-entries)))))
     ((string-prefix-p "(" (string-trim-left in))
      (when (string-match "\\([[:alnum:]-+*/_~!?<>=]+\\)\\'" in)
        (let* ((prefix (match-string 1 in))
               (beg (match-beginning 1))
               (completion (try-completion prefix obarray
                                           (lambda (s) (or (fboundp s) (boundp s)))))
               (all (all-completions prefix obarray
                                     (lambda (s) (or (fboundp s) (boundp s))))))
          (when (stringp completion)
            (setq lispm-desktop-genera--listener-input
                  (concat (substring in 0 beg) completion)))
          (setq lispm-desktop-genera--listener-output
                (if all
                    (format "Completions: %s"
                            (string-join (seq-take (sort all #'string<) 8) ", "))
                  "No symbol completions."))
          (lispm-desktop-genera--refresh-listener))))
     (t
      (let* ((names (mapcar #'car (lispm-desktop-genera--command-entries)))
             (completion-ignore-case t)
             (completion (try-completion in names))
             (all (all-completions in names)))
        (when (stringp completion)
          (let ((canon (seq-find (lambda (n) (string-equal-ignore-case completion n))
                                 names)))
            (setq lispm-desktop-genera--listener-input (or canon completion))))
        (setq lispm-desktop-genera--listener-output
              (if all
                  (format "Matches: %s" (string-join (seq-take all 6) ", "))
                "No matching commands (type a Lisp form or \"Help Commands\")."))
        (lispm-desktop-genera--refresh-listener))))))

(defun lispm-desktop-genera-listener-ret ()
  "Execute the live input at `Command: █' on `Dynamic Lisp Listener 1'.
When `Command: █' is empty on the Listener surface, display available commands
inline without opening a minibuffer completion list that could preselect one."
  (interactive)
  (let ((combined (string-trim (concat (or lispm-desktop-genera--listener-input "")
                                       (or lispm-desktop-genera--listener-working-text "")))))
    (setq lispm-desktop-genera--listener-input ""
          lispm-desktop-genera--listener-working-text nil
          lispm-desktop-genera--listener-history-index nil)
    (lispm-desktop-genera--clear-ns-working-overlay)
    (if (not (string-empty-p combined))
        (lispm-desktop-genera-command combined)
      (if (not lispm-desktop-genera--listener-ai-active)
          (lispm-desktop-genera-listener-complete)
        (lispm-desktop-genera--refresh-listener)))))

(provide 'lispm-desktop-genera-listener)
;;; lispm-desktop-genera-listener.el ends here
