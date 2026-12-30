;;; lispm-desktop-settings-models.el --- Models for Settings  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-settings.el.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-form)
(require 'lispm-desktop-popup)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-settings-preferences "settings/lispm-desktop-settings-preferences")

(declare-function lispm-desktop-settings--sandbox-entries "settings/lispm-desktop-settings-sandbox" (entries width))
(declare-function lispm-desktop-settings--truncate "settings/lispm-desktop-settings-updates" (text width))
(defvar lispm-efforts)
(defvar lispm-permission-classes)
(defvar lispm-permission-actions)
(defvar lispm-auto-approve-all)
(defvar lispm-compact-sizes)
(defvar lispm-compact-threshold)
(defvar lispm-compact-save-memory)
(defvar lispm-git)
(defvar lispm-prolog-enabled)
(defvar lispm-settings-variables)
(defvar lispm-default-role)
(defvar lispm-backends)
(defvar lispm-compact-idle)
(defvar lispm-memory-sizes)
(defvar lispm-memory-model)
(defvar lispm-episodes)
(defvar lispm-skill-directories)
(declare-function lispm-desktop-settings--sandbox-p "lispm-desktop-settings" ())
(declare-function lispm-desktop-settings--skills-p "lispm-desktop-settings" ())
(declare-function lispm-desktop-settings--mcp-p "lispm-desktop-settings" ())
(declare-function lispm-desktop-settings-select "lispm-desktop-settings" (panel))
(declare-function lispm-model-status "lispm-settings" ())
(declare-function lispm-model-choices "lispm-settings" ())
(declare-function lispm-set-model "lispm-settings" (backend model &optional save))
(declare-function lispm-set-effort "lispm-settings" (effort &optional save))
(declare-function lispm-set-auto-approve-all "lispm-settings" (flag &optional save))
(declare-function lispm-effort-name "lispm-settings" (effort))
(declare-function lispm-backend-actions "lispm-settings" ())
(declare-function lispm-backend-name "lispm-core" ())
(declare-function lispm-backend "lispm-core" (name))
(declare-function lispm-backend-remove "lispm-settings" (name &optional save))
(declare-function lispm-backend-api-name "lispm-settings" (api))
(declare-function lispm-backend-form "lispm-backend-form" (&optional name))
(declare-function lispm-model-setup-form "lispm-backend-form" ())
(declare-function lispm-settings-set "lispm-settings" (variable value &optional save))
(declare-function lispm-permission-class-description "lispm-settings" (class))
(declare-function lispm-permission-action-name "lispm-settings" (action))
(declare-function lispm-default-permission "lispm-settings" (class))
(declare-function lispm-set-default-permission "lispm-settings" (class action &optional save))
(declare-function lispm-trusted-skill-files "lispm-settings" ())
(declare-function lispm-skill-name "lispm-skills" (file))
(declare-function lispm-default-role-choices "lispm-settings" ())
(declare-function lispm-set-compact-idle "lispm-settings" (on &optional save))
(declare-function lispm-memory-size "lispm-settings" ())
(declare-function lispm-memory-size-name "lispm-settings" (size))
(declare-function lispm-memory-size-note "lispm-settings" (size))
(declare-function lispm-set-memory-size "lispm-settings" (size &optional save))
(declare-function lispm-memory-model-choices "lispm-settings" ())
(declare-function lispm-set-memory-model "lispm-settings" (model &optional save))
(declare-function lispm-untrust-skill "lispm-settings" (file))
(declare-function lispm-compact-size "lispm-settings" ())
(declare-function lispm-compact-size-name "lispm-settings" (size))
(declare-function lispm-compact-size-note "lispm-settings" (size))
(declare-function lispm-set-compact-size "lispm-settings" (size &optional save))
(declare-function lispm-open-memory "lispm-settings" (file))
(declare-function lispm-set-default-role "lispm-settings" (role &optional save))
(declare-function lispm-skill-directory-builtin-p "lispm-settings" (directory))
(declare-function lispm-skill-directory-count "lispm-settings" (directory))
(declare-function lispm-add-skill-directory "lispm-settings" (directory &optional save))
(declare-function lispm-remove-skill-directory "lispm-settings" (directory &optional save))
(declare-function lispm-role-name "lispm-core" (role))
(declare-function lispm-role-description "lispm-core" (role))

(defun lispm-desktop-settings--model-items ()
  "Return the items of the menu choosing the model LispM's agents use: the
models of each backend, a separator between backends, then Other Model…."
  (let* ((status (lispm-model-status))
         (backend (plist-get status :backend))
         (model (plist-get status :model))
         (choices (lispm-model-choices))
         (backends (delete-dups (mapcar (lambda (choice) (plist-get choice :backend)) choices)))
         (items nil))
    (dolist (name backends)
      (when items
        (push 'separator items))
      (dolist (choice choices)
        (when (eq (plist-get choice :backend) name)
          (let ((label (or (plist-get choice :label) (plist-get choice :model))))
            (push (list :label (if (cdr backends) (format "%s (%s)" label name) label)
                        :checked (and (eq name backend) (equal (plist-get choice :model) model))
                        :action (lambda () (lispm-set-model name (plist-get choice :model) t)))
                  items)))))
    (when items
      (push 'separator items))
    (push (list :label (lispm-desktop-tr "Other Model…")
                :enabled (or (fboundp 'lispm-model-setup-form)
                             (fboundp 'lispm-backend-form)
                             (and (assq backend lispm-backends) t))
                :action #'lispm-desktop-settings--other-model)
          items)
    (nreverse items)))

(defun lispm-desktop-settings--other-model ()
  "Open the model setup form to choose or enter another model."
  (interactive)
  (cond
   ((and (not noninteractive) (fboundp 'lispm-model-setup-form))
    (lispm-desktop-settings--show-backend-form (lispm-model-setup-form)))
   ((and (not noninteractive) (fboundp 'lispm-backend-form))
    (lispm-desktop-settings--edit-backend))
   (t
    (let* ((status (lispm-model-status))
           (backend (plist-get status :backend))
           (model (string-trim (read-string (lispm-desktop-tr "Model of %s: " backend) (plist-get status :model)))))
      (unless (string-empty-p model)
        (lispm-set-model backend model t))))))

(defun lispm-desktop-settings--popup-under-button (items)
  "Pop up the menu of ITEMS under the push button pressed."
  (let* ((window (get-buffer-window (current-buffer) t))
         (pt (or (and (mouse-event-p last-input-event)
                      (posn-point (event-start last-input-event)))
                 (point)))
         (position (if (window-live-p window)
                       (or (posn-at-point pt window) pt)
                     pt)))
    (pcase-let ((`(,x . ,y) (lispm-desktop-popup-frame-xy position)))
      (let ((lispm-ui-menu-parent (and (window-live-p window)
                                       (window-frame window))))
        (lispm-ui-menu items x
                       (and y (+ y (if (lispm-desktop-tty-p)
                                       1
                                     (+ lispm-ui-button-height 2)))))))))

(defun lispm-desktop-settings--choose-model ()
  "Pop up the models to choose from under the button pressed, and have
LispM's agents use the one chosen, now and at later starts."
  (lispm-desktop-settings--popup-under-button (lispm-desktop-settings--model-items)))

(defun lispm-desktop-settings--backend-line ()
  "Insert the backend agents that name no model use: its name, the API it
speaks, its address and its other models."
  (let* ((name (lispm-backend-name))
         (backend (and name (lispm-backend name))))
    (if (null backend)
        (insert (propertize (lispm-desktop-tr "No backend") 'face 'bold))
      (insert (propertize (symbol-name name) 'face 'bold)
              (propertize " · " 'face 'shadow)
              (let ((api (or (plist-get backend :api) 'anthropic)))
                (if (fboundp 'lispm-backend-api-name)
                    (lispm-backend-api-name api)
                  (pcase api
                    ('anthropic (lispm-desktop-tr "Anthropic-compatible"))
                    ('openai (lispm-desktop-tr "OpenAI-compatible"))
                    (_ (format "%s" api)))))
              (propertize " · " 'face 'shadow)
              (propertize (or (plist-get backend :url) "") 'face 'shadow))
      (when-let* ((models (plist-get backend :models)))
        (insert "\n" (lispm-desktop-settings--indent)
                (propertize (lispm-desktop-tr "Other models: ") 'face 'shadow)
                (mapconcat #'identity models ", "))))))

(defvar-local lispm-desktop-settings--backend-form nil
  "Non-nil in the buffer of the backend form the LispM panel shows.")

(defun lispm-desktop-settings--show-backend-form (form)
  "Show FORM, the buffer of a backend's form, in its window."
  (lispm-desktop-form-show 'backend-form form 'lispm-desktop-settings--backend-form))

(defun lispm-desktop-settings--add-backend ()
  "Add a backend, in its form."
  (interactive)
  (lispm-desktop-settings--show-backend-form (lispm-backend-form)))

(defun lispm-desktop-settings--edit-backend ()
  "Change the backend agents that name no model use, in its form."
  (interactive)
  (if-let* ((name (lispm-backend-name)))
      (lispm-desktop-settings--show-backend-form (lispm-backend-form name))
    (lispm-desktop-settings--add-backend)))

(defun lispm-desktop-settings--set-backend-key ()
  "Open a backend's form to set its API key.
When a backend is chosen, open its form; when none is chosen yet,
offer the backends of `lispm-backends'."
  (interactive)
  (cond ((lispm-backend-name)
         (lispm-desktop-settings--show-backend-form (lispm-backend-form (lispm-backend-name))))
        ((null lispm-backends)
         (lispm-desktop-settings--add-backend))
        ((null (cdr lispm-backends))
         (lispm-desktop-settings--show-backend-form (lispm-backend-form (caar lispm-backends))))
        (t
         (lispm-desktop-settings--popup-under-button
          (mapcar (pcase-lambda (`(,name . ,props))
                    (let ((model (plist-get props :model)))
                      (list :label (if model (format "%s (%s)" name model) (symbol-name name))
                            :action (lambda ()
                                      (lispm-desktop-settings--show-backend-form
                                       (lispm-backend-form name))))))
                  lispm-backends)))))

(defun lispm-desktop-settings--remove-backend (&optional target)
  "Remove TARGET backend (or the active backend) once you agree."
  (interactive)
  (let ((name (or target (lispm-backend-name))))
    (unless name
      (user-error "%s" (lispm-desktop-tr "There is no backend")))
    (when (yes-or-no-p (lispm-desktop-tr "Remove the backend %s, and its key?" name))
      (lispm-backend-remove name t))))

(defun lispm-desktop-settings--backends-list (active)
  "Insert a list of all configured `lispm-backends', highlighting ACTIVE."
  (when (> (length lispm-backends) 1)
    (insert "\n")
    (pcase-dolist (`(,name . ,props) lispm-backends)
      (let* ((current-p (eq name active))
             (model (plist-get props :model))
             (url (or (plist-get props :url) "")))
        (insert (lispm-desktop-settings--indent))
        (lispm-desktop-settings--radio-button
         (symbol-name name) current-p
         (lambda () (lispm-set-model name model t))
         (lispm-desktop-tr "Choose %s" (symbol-name name)))
        (unless (string-empty-p url)
          (insert (propertize (concat "  " url) 'face 'shadow)))
        (when (fboundp 'lispm-backend-form)
          (insert "  ")
          (lispm-desktop-settings--button
           (lispm-desktop-tr "Change…")
           (lambda () (lispm-desktop-settings--show-backend-form (lispm-backend-form name)))
           (lispm-desktop-tr "Change the backend agents that name no model use")))
        (when (fboundp 'lispm-backend-remove)
          (insert " ")
          (lispm-desktop-settings--button
           (lispm-desktop-tr "Remove…")
           (lambda () (lispm-desktop-settings--remove-backend name))
           (lispm-desktop-tr "Remove the backend agents that name no model use")))
        (insert "\n")))))

(defun lispm-desktop-settings--lispm-model ()
  "Insert the LispM panel's Model group: the model LispM's agents use, its
effort, the backend it asks and how that stands, and what can be done
about it."
  (let* ((status (lispm-model-status))
         (backend (plist-get status :backend))
         (model (plist-get status :model)))
    (lispm-desktop-settings--heading (lispm-desktop-tr "Model"))
    (insert (lispm-desktop-settings--indent))
    (if model
        (insert (propertize model 'face 'bold) "  "
                (propertize (lispm-desktop-tr "via %s" backend) 'face 'shadow) "  ")
      (insert (propertize (lispm-desktop-tr "None") 'face 'bold) "  "))
    (lispm-desktop-settings--button (lispm-desktop-tr "Choose…") #'lispm-desktop-settings--choose-model
                                    (lispm-desktop-tr "Choose the model agents use"))
    (insert "\n" (lispm-desktop-settings--indent))
    (lispm-desktop-settings--backend-line)
    ;; The backend agents that name no model use: change it, add one, or
    ;; remove it.
    (insert "\n" (lispm-desktop-settings--indent))
    (when (fboundp 'lispm-backend-form)
      (when (or (and (null backend) lispm-backends)
                (and backend (memq (plist-get status :state) '(no-key unchecked))))
        (lispm-desktop-settings--button (lispm-desktop-tr "Set Key…")
                                        #'lispm-desktop-settings--set-backend-key
                                        (lispm-desktop-tr "Set the API key of a model backend"))
        (insert " "))
      (when backend
        (lispm-desktop-settings--button (lispm-desktop-tr "Change…")
                                        #'lispm-desktop-settings--edit-backend
                                        (lispm-desktop-tr "Change the backend agents that name no model use"))
        (insert " "))
      (lispm-desktop-settings--button (lispm-desktop-tr "Add…")
                                      #'lispm-desktop-settings--add-backend
                                      (lispm-desktop-tr "Add a backend: a server of models, and where its key comes from")))
    (when (and backend (fboundp 'lispm-backend-remove))
      (insert " ")
      (lispm-desktop-settings--button (lispm-desktop-tr "Remove…")
                                      #'lispm-desktop-settings--remove-backend
                                      (lispm-desktop-tr "Remove the backend agents that name no model use")))
    (insert "\n")
    (lispm-desktop-settings--paragraph (plist-get status :message))
    (lispm-desktop-settings--backends-list backend)
    (insert "\n" (lispm-desktop-settings--indent) (propertize (lispm-desktop-tr "Effort: ") 'face 'shadow))
    (pcase-dolist (`(,effort . ,_) lispm-efforts)
      (let ((name (lispm-effort-name effort)))
        (lispm-desktop-settings--radio-button name (equal effort (plist-get status :effort))
                                              (lambda () (lispm-set-effort effort t))
                                              (lispm-desktop-tr "Choose %s" name))
        (insert "  ")))
    (insert "\n\n" (lispm-desktop-settings--indent))
    ;; What programs providing models offer: setting one up, a key.
    (pcase-dolist (`(,label ,function ,help) (lispm-backend-actions))
      (lispm-desktop-settings--button label function help)
      (insert " "))
    (insert "\n\n")
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr "Agents whose role names no model take a change from their next request on; more effort thinks longer, and costs more."))))

(defun lispm-desktop-settings--permission-columns ()
  "Return where the Permissions table's columns start: an alist from each
action of `lispm-permission-actions' to its distance from the pane's
right edge, as `lispm-desktop-align-right' takes it, each column as wide
as its name."
  (let ((right (lispm-desktop-px (+ (* 2 lispm-desktop-settings--group-margin) 6)))
        (columns nil))
    (pcase-dolist (`(,action . ,_) (reverse lispm-permission-actions))
      (let ((name (lispm-permission-action-name action)))
        (setq right (+ right (lispm-desktop-px 14)
                       (max (lispm-ui-text-width name 'shadow) (lispm-desktop-px 18))))
        (push (cons action right) columns)))
    columns))

(defun lispm-desktop-settings--untrust-skill ()
  "Ask for a project's skill whose code runs unasked, and have agents ask
before running it again."
  (let ((files (mapcar #'abbreviate-file-name (lispm-trusted-skill-files))))
    (lispm-untrust-skill (completing-read (lispm-desktop-tr "Trust no longer the skill: ") files nil t))))

(defun lispm-desktop-settings--lispm-permissions ()
  "Insert the LispM panel's Permissions group: what the default policy
lets each class of tools do, as a table of radio buttons, the projects'
skills whose code is trusted, and the way to the Sandbox panel."
  (let* ((columns (lispm-desktop-settings--permission-columns))
         (window (get-buffer-window (current-buffer) t))
         (room (- (if window (window-body-width window t) 500)
                  (lispm-desktop-px 24) (cdar columns) (lispm-desktop-px 8))))
    (lispm-desktop-settings--heading (lispm-desktop-tr "Permissions"))
    (lispm-desktop-settings--paragraph (lispm-desktop-tr "What agents may do without asking you:"))
    (insert (lispm-desktop-settings--indent))
    (pcase-dolist (`(,action . ,right) columns)
      (insert (propertize " " 'display `(space :align-to ,(lispm-desktop-align-right right)))
              (propertize (lispm-permission-action-name action) 'face 'shadow)))
    (insert "\n")
    (pcase-dolist (`(,class . ,_) lispm-permission-classes)
      (let ((chosen (lispm-default-permission class))
            (description (lispm-permission-class-description class)))
        (insert (lispm-desktop-settings--indent) (lispm-desktop-settings--fit description room))
        (pcase-dolist (`(,action . ,right) columns)
          (insert (propertize " " 'display `(space :align-to ,(lispm-desktop-align-right right))))
          (lispm-desktop-settings--radio-button
           "" (eq chosen action) (lambda () (lispm-set-default-permission class action t))
           (lispm-desktop-tr "%s: %s" (lispm-permission-action-name action) description)))
        (insert "\n")))
    (insert "\n")
    (when (fboundp 'lispm-set-auto-approve-all)
      (lispm-desktop-settings--check-box
       (lispm-desktop-tr "Auto-approve outside root and always-ask tools")
       (bound-and-true-p lispm-auto-approve-all)
       (lambda () (lispm-set-auto-approve-all (not (bound-and-true-p lispm-auto-approve-all)) t))
       (lispm-desktop-tr "when the tool class is set to Allow"))
      (insert "\n"))
    (lispm-desktop-settings--paragraph (lispm-desktop-tr "A role's own policy comes first for its agents."))
    (insert "\n")
    (if-let* ((files (lispm-trusted-skill-files)))
        (progn
          (lispm-desktop-settings--paragraph
           (lispm-desktop-tr "Projects' skills whose code runs unasked: %s."
                             (lispm-desktop-settings--sandbox-entries
                              (mapcar #'lispm-skill-name files) 40)))
          (insert (lispm-desktop-settings--indent))
          (lispm-desktop-settings--button (lispm-desktop-tr "Remove…") #'lispm-desktop-settings--untrust-skill
                                          (lispm-desktop-tr "Have agents ask again before running a skill's code"))
          (insert "\n"))
      (lispm-desktop-settings--paragraph
       (lispm-desktop-tr "A project's skill runs its code once you trust it; you trust none yet.")))
    (when (lispm-desktop-settings--sandbox-p)
      (insert "\n" (lispm-desktop-settings--indent))
      (lispm-desktop-settings--button (lispm-desktop-tr "Sandbox…") (lambda () (lispm-desktop-settings-select 'sandbox))
                                      (lispm-desktop-tr "Show the Sandbox panel"))
      (insert "  " (propertize (lispm-desktop-tr "what commands may do once they run") 'face 'shadow) "\n"))))

(defun lispm-desktop-settings--memory-model-items ()
  "The menu of the models that may consolidate memory: each agent's own,
the models of the backend agents use, and Other Model…."
  (append
   (list (list :label (lispm-desktop-tr "Each agent's own model") :checked (null lispm-memory-model)
               :action (lambda () (lispm-set-memory-model nil t))))
   (when-let* ((models (lispm-memory-model-choices)))
     (cons 'separator
           (mapcar (lambda (model)
                     (list :label model :checked (equal model lispm-memory-model)
                           :action (lambda () (lispm-set-memory-model model t))))
                   models)))
   (list 'separator
         (list :label (lispm-desktop-tr "Other Model…") :action #'lispm-desktop-settings--other-memory-model))))

(defun lispm-desktop-settings--memory-model-form ()
  "Make the form that sets the model consolidating long-term memory."
  (let ((buffer
         (lispm-ui-form
          (lispm-desktop-tr "Memory Model")
          `((model :type text :label ,(lispm-desktop-tr "Model")
                   :value ,(or lispm-memory-model "")
                   :help ,(lispm-desktop-tr "The model that consolidates long-term memory; leave empty to use each agent's own model.")))
          :submit (lispm-desktop-tr "Save")
          :cancel (lispm-desktop-tr "Cancel")
          :on-submit (lambda (values)
                       (let ((model (string-trim (or (alist-get 'model values) ""))))
                         (lispm-set-memory-model (unless (string-empty-p model) model) t))))))
    (with-current-buffer buffer
      (when-let* ((widget (alist-get 'model (lispm-ui-form-widgets buffer))))
        (goto-char (or (widget-field-start widget) (widget-get widget :from)))))
    buffer))

(defun lispm-desktop-settings--other-memory-model ()
  "Open the form to set the model that consolidates memory."
  (interactive)
  (if (and (not noninteractive) (fboundp 'lispm-ui-form))
      (lispm-desktop-settings--show-backend-form (lispm-desktop-settings--memory-model-form))
    (lispm-set-memory-model (read-string (lispm-desktop-tr "Model consolidating memory: ") lispm-memory-model) t)))

(defun lispm-desktop-settings--choose-memory-model ()
  "Pop up the models that may consolidate memory under the button pressed."
  (lispm-desktop-settings--popup-under-button (lispm-desktop-settings--memory-model-items)))

(defun lispm-desktop-settings--lispm-memory-budget ()
  "Insert the long-term part of the LispM panel's Memory group: the size a
memory consolidates itself past, the episodes kept, and the model that
consolidates."
  (let ((size (lispm-memory-size)))
    (insert "\n")
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr "A memory grown past its size consolidates itself: entries merged, folded or dropped, each change a commit:"))
    (pcase-dolist (`(,choice . ,_) lispm-memory-sizes)
      (let ((name (lispm-memory-size-name choice)))
        (lispm-desktop-settings--radio name (eq size choice) (lambda () (lispm-set-memory-size choice t))
                                       (lispm-desktop-settings--fit (lispm-memory-size-note choice)
                                                                    (lispm-desktop-settings--note-room name)))))
    (unless size
      (lispm-desktop-settings--radio (lispm-desktop-tr "Your own size") t #'ignore
                                     (lispm-desktop-tr "consolidated past your own budget")))
    (unless lispm-git
      (lispm-desktop-settings--paragraph
       (lispm-desktop-tr "Without a history in git, memory is never consolidated.")))
    (insert "\n")
    (lispm-desktop-settings--check-box
     (lispm-desktop-tr "Keep episodes") lispm-episodes
     (lambda () (lispm-settings-set 'lispm-episodes (not lispm-episodes) t))
     (lispm-desktop-tr "summaries of past conversations, by day, week and month"))
    (insert (lispm-desktop-settings--indent)
            (propertize (lispm-desktop-tr "Consolidated by: ") 'face 'shadow)
            (propertize (or lispm-memory-model (lispm-desktop-tr "Each agent's own model")) 'face 'bold) "  ")
    (lispm-desktop-settings--button (lispm-desktop-tr "Choose…") #'lispm-desktop-settings--choose-memory-model
                                    (lispm-desktop-tr "Choose the model that consolidates memory"))
    (insert "\n")))

(defun lispm-desktop-settings--lispm-memory ()
  "Insert the LispM panel's Memory group: how large conversations grow
before they are summed up, and whether at idle, whether memory is saved
first, git's history, how large long-term memory grows before it
consolidates itself (with a LispM Agent that does), and Show Memory…."
  (let ((size (lispm-compact-size)))
    (lispm-desktop-settings--heading (lispm-desktop-tr-in "agents' memory" "Memory"))
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr "A conversation grown past its size is summed up, and goes on from the summary:"))
    (pcase-dolist (`(,choice . ,_) lispm-compact-sizes)
      (let ((name (lispm-compact-size-name choice)))
        (lispm-desktop-settings--radio name (eq size choice) (lambda () (lispm-set-compact-size choice t))
                                       (lispm-desktop-settings--fit (lispm-compact-size-note choice)
                                                                    (lispm-desktop-settings--note-room name)))))
    (unless size
      (lispm-desktop-settings--radio (lispm-desktop-tr "Your own size") t #'ignore
                                     (lispm-desktop-tr "summed up past %d tokens" lispm-compact-threshold)))
    (insert "\n")
    (when (fboundp 'lispm-set-compact-idle)
      (lispm-desktop-settings--check-box
       (lispm-desktop-tr "Sum up while idle") lispm-compact-idle
       (lambda () (lispm-set-compact-idle (not lispm-compact-idle) t))
       (lispm-desktop-tr "so the next request does not wait")))
    (lispm-desktop-settings--check-box
     (lispm-desktop-tr "Save memory before summing up") lispm-compact-save-memory
     (lambda () (lispm-settings-set 'lispm-compact-save-memory (not lispm-compact-save-memory) t))
     (lispm-desktop-tr "what should outlive the conversation"))
    (lispm-desktop-settings--check-box
     (lispm-desktop-tr "Keep a history in git") lispm-git
     (lambda () (lispm-settings-set 'lispm-git (not lispm-git) t))
     (lispm-desktop-tr "each change a commit"))
    (when (and (boundp 'lispm-prolog-enabled)
               (boundp 'lispm-settings-variables)
               (memq 'lispm-prolog-enabled lispm-settings-variables))
      (lispm-desktop-settings--check-box
       (lispm-desktop-tr "Embedded Prolog queries") lispm-prolog-enabled
       (lambda () (lispm-settings-set 'lispm-prolog-enabled (not lispm-prolog-enabled) t)))
      (lispm-desktop-settings--paragraph
       (lispm-desktop-tr "Enable relational Org-mode queries via the embedded Prolog engine (experimental, off by default).")))
    (when (fboundp 'lispm-set-memory-size)
      (lispm-desktop-settings--lispm-memory-budget))
    (insert "\n" (lispm-desktop-settings--indent))
    (lispm-desktop-settings--button (lispm-desktop-tr "Show Memory…") (lambda () (call-interactively #'lispm-open-memory))
                                    (lispm-desktop-tr "Open the memory of a project or a role, or a task list"))
    (insert "\n")))

(defun lispm-desktop-settings--popup-menu-p ()
  "Return non-nil when settings buttons should open a graphical popup menu."
  (and (not noninteractive) (lispm-ui-popup-available-p)))

(defun lispm-desktop-settings--add-skill-directory ()
  "Ask for a directory of skills, and add it to those agents read, last."
  (lispm-add-skill-directory (read-directory-name (lispm-desktop-tr "Directory of skills: ") "~/" nil t) t))

(defun lispm-desktop-settings--remove-skill-directory (&optional directory)
  "Take DIRECTORY out of those agents read; its skills stay where they are.
Without DIRECTORY, pop up the removable directories under the button pressed."
  (if directory
      (lispm-remove-skill-directory directory t)
    (let ((directories (mapcar #'abbreviate-file-name
                               (seq-remove #'lispm-skill-directory-builtin-p lispm-skill-directories))))
      (if (lispm-desktop-settings--popup-menu-p)
          (lispm-desktop-settings--popup-under-button
           (mapcar (lambda (dir)
                     (list :label dir
                           :action (lambda () (lispm-remove-skill-directory dir t))))
                   directories))
        (lispm-remove-skill-directory
         (completing-read (lispm-desktop-tr "Take out the directory of skills: ") directories nil t nil nil
                          (car (last directories)))
         t)))))

(defun lispm-desktop-settings--skill-directories-body ()
  "Insert the list of skill directories and the Add… and Remove… buttons."
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "Skills come from these directories, a later one's replacing an earlier one's of the same name:"))
  (dolist (directory lispm-skill-directories)
    (let* ((builtin (lispm-skill-directory-builtin-p directory))
           (count (lispm-skill-directory-count directory))
           (name (if builtin
                     "builtin"
                   (abbreviate-file-name directory))))
      (insert (lispm-desktop-settings--indent)
              (lispm-desktop-settings--truncate name 40) "  "
              (propertize (if (file-directory-p directory)
                              (lispm-desktop-tr-n "%d skill" "%d skills" count count)
                            (lispm-desktop-tr "not there yet"))
                          'face 'shadow))
      (unless builtin
        (insert "  ")
        (lispm-desktop-settings--button
         (lispm-desktop-tr "Delete")
         (lambda () (lispm-desktop-settings--remove-skill-directory directory))
         (lispm-desktop-tr "Take a directory out of those skills come from")))
      (insert "\n")))
  (insert "\n" (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Add…") #'lispm-desktop-settings--add-skill-directory
                                  (lispm-desktop-tr "Add a directory of skills"))
  (when (seq-remove #'lispm-skill-directory-builtin-p lispm-skill-directories)
    (insert " ")
    (lispm-desktop-settings--button (lispm-desktop-tr "Remove…") #'lispm-desktop-settings--remove-skill-directory
                                    (lispm-desktop-tr "Take a directory out of those skills come from"))))

(defun lispm-desktop-settings--lispm-roles ()
  "Insert the LispM panel's Roles & Skills group: the role agents start
with, and the directories of skills, with Add… and Remove…."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Roles & Skills"))
  (lispm-desktop-settings--paragraph (lispm-desktop-tr "Agents started without choosing a role are:"))
  (dolist (role (lispm-default-role-choices))
    (let ((name (symbol-name (lispm-role-name role)))
          (description (lispm-role-description role)))
      (lispm-desktop-settings--radio name (eq (lispm-role-name role) lispm-default-role)
                                     (lambda () (lispm-set-default-role (lispm-role-name role) t))
                                     (and description
                                          (lispm-desktop-settings--fit description
                                                                       (lispm-desktop-settings--note-room name))))))
  (insert "\n")
  (lispm-desktop-settings--skill-directories-body)
  (when (or (lispm-desktop-settings--skills-p) (lispm-desktop-settings--mcp-p))
    (insert "\n\n" (lispm-desktop-settings--indent))
    (when (lispm-desktop-settings--skills-p)
      (lispm-desktop-settings--button (lispm-desktop-tr "Skills…")
                                      (lambda () (lispm-desktop-settings-select 'skills))
                                      (lispm-desktop-tr "Show the Skills panel"))
      (insert " "))
    (when (lispm-desktop-settings--mcp-p)
      (lispm-desktop-settings--button (lispm-desktop-tr "MCP…")
                                      (lambda () (lispm-desktop-settings-select 'mcp))
                                      (lispm-desktop-tr "Show the MCP panel"))))
  (insert "\n"))

(defun lispm-desktop-settings--lispm ()
  "Insert the LispM panel: the model LispM's agents use, what they may do
without asking, how their conversations are summed up and remembered,
and their roles and skills.  LispM Agent's lispm-settings.el does the
rest; programs providing models add to the Model group through it."
  (lispm-desktop-settings--lispm-model)
  (lispm-desktop-settings--lispm-permissions)
  (lispm-desktop-settings--lispm-memory)
  (lispm-desktop-settings--lispm-roles))

(provide 'lispm-desktop-settings-models)
;;; lispm-desktop-settings-models.el ends here
