;;; lispm-desktop-app-ui-controls.el --- Application buttons, menus and keys  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Present the application commands in its header, menus and keyboard reference.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-popup)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-needs)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-app-ui-commands "app-ui/lispm-desktop-app-ui-commands")

(declare-function lispm-desktop-app-ui--fit-frame "lispm-desktop-app-ui" (window &optional padding))
(declare-function lispm-desktop-app-ui-needs "lispm-desktop-app-ui" (app))

(defvar lispm-desktop-app-ui-bottom)

;;;; The strip of buttons

(defconst lispm-desktop-app-ui--target 'lispm-desktop-app-ui-button
  "What the strip's push buttons are, held down, with their place: see
`lispm-desktop-platinum-press'.")

(defun lispm-desktop-app-ui--press (event)
  "Hold the strip's button EVENT pressed, running its command if let go on it."
  (interactive "e")
  (let* ((start (event-start event))
         (string (posn-string start))
         (command (and string (get-text-property (cdr string) 'lispm-desktop-app-ui-command (car string))))
         (window (posn-window start)))
    (when command
      (lispm-desktop-platinum-press start (lispm-desktop-platinum-same-target-p start)
                                    (lambda () (lispm-desktop-app-ui-call window command))))))

(defvar-keymap lispm-desktop-app-ui--button-map
  :doc "Keymap of a push button in an application's strip."
  "<header-line> <down-mouse-1>" #'lispm-desktop-app-ui--press
  "<header-line> <mouse-1>" #'ignore)

(defun lispm-desktop-app-ui--button (label command enabled index)
  "Return the strip's INDEXth button, reading LABEL, running COMMAND,
dimmed unless ENABLED."
  (let ((target (list lispm-desktop-app-ui--target index)))
    (if (not enabled)
        (lispm-desktop-platinum-header-button label 'disabled)
      (propertize (lispm-desktop-platinum-header-button
                   label (and (lispm-desktop-platinum-pressed-p target) 'pressed))
                  'help-echo (let ((keys (where-is-internal command nil t)))
                               (if keys (lispm-desktop-tr "%s (%s)" label (key-description keys)) label))
                  'lispm-desktop-platinum-target target
                  'lispm-desktop-app-ui-command command
                  'keymap lispm-desktop-app-ui--button-map))))

(defun lispm-desktop-app-ui--label ()
  "Return what the strip says after its buttons, in the language LispM
speaks, or nil."
  (when-let* ((label (lispm-desktop-app-ui-get :label))
              (text (lispm-desktop-app-ui--safely label)))
    (lispm-desktop-tr text)))

(defun lispm-desktop-app-ui-strip ()
  "Return the strip under the window's title bar: its push buttons, then
what the application says there, as Finder windows' strips."
  (let ((left 0) (index 0))
    (concat
     (mapconcat (pcase-lambda (`(,label ,command ,enabled))
                  (setq left (+ left (lispm-desktop-platinum-header-button-width label)))
                  (lispm-desktop-app-ui--button label command enabled (cl-incf index)))
                (lispm-desktop-app-ui-buttons) "")
     (lispm-desktop-platinum-header-strip (lispm-desktop-app-ui--label) left))))

(defun lispm-desktop-app-ui--strip-p ()
  "Return non-nil when the current buffer's window has a strip of buttons."
  (or (lispm-desktop-app-ui-buttons) (lispm-desktop-app-ui-get :label)))

;;;; Menus

(defun lispm-desktop-app-ui--key (action window)
  "Return the key ACTION, a command, is typed with in WINDOW, or nil."
  (when (and (symbolp action) (window-live-p window))
    (with-current-buffer (window-buffer window)
      (when-let* ((keys (seq-find #'lispm-ui-menu-keyboard-p
                                  (where-is-internal action (list (current-local-map))))))
        (key-description keys)))))

(defun lispm-desktop-app-ui--in-window (window items &optional translate)
  "Return menu ITEMS acting in WINDOW: their commands run there, with the
keys typing them there shown, and so do their submenus'.  TRANSLATE
non-nil translates their labels, in English, as a skin's menus are."
  (mapcar (lambda (item)
            (if (not (consp item))
                item
              (let ((action (plist-get item :action))
                    (submenu (plist-get item :submenu))
                    (label (plist-get item :label))
                    (item (copy-sequence item)))
                (when (and translate (stringp label))
                  (setq item (plist-put item :label (lispm-desktop-tr label))))
                (when action
                  (unless (plist-get item :key)
                    (setq item (plist-put item :key (lispm-desktop-app-ui--key action window))))
                  (setq item (plist-put item :action (lambda () (lispm-desktop-app-ui-call window action)))))
                (when (functionp submenu)
                  (setq item (plist-put item :submenu
                                        (lambda ()
                                          (lispm-desktop-app-ui--in-window
                                           window (with-selected-window window (funcall submenu))
                                           translate)))))
                item)))
          items))

(defun lispm-desktop-app-ui--own-menu (app window)
  "Return the menu of APP's window when its mode has none in the menu bar:
:menu, translated, or one listing its commands, the strip's first, under
its name, or Game for a game."
  (with-current-buffer (window-buffer window)
    (pcase-let* ((own (lispm-desktop-app-ui-get :menu))
                 (`(,title . ,items)
                  (if own
                      (cons (lispm-desktop-tr (car own)) (cdr own))
                    (let* ((commands (lispm-desktop-app-ui-commands))
                           (buttons (delq nil (mapcar (lambda (button) (assq (nth 1 button) commands))
                                                      (lispm-desktop-app-ui-buttons))))
                           (others (seq-take (seq-difference commands buttons) 24))
                           (item (pcase-lambda (`(,command ,keys . ,_))
                                   (list :label (lispm-desktop-app-ui-command-label command) :action command
                                         :key (key-description keys)))))
                      (cons (if (lispm-desktop-app-ui-game-p app)
                                (lispm-desktop-tr "Game")
                              (lispm-desktop-app-ui-name app))
                            (lambda ()
                              `(,@(mapcar item buttons) ,@(and buttons others '(separator))
                                ,@(mapcar item others))))))))
      (when items
        (list (list (intern (format "lispm-desktop-app-ui-%s-own" app)) title
                    (lambda () (lispm-desktop-app-ui--in-window
                                window (with-selected-window window (funcall items)) (and own t)))))))))

(defun lispm-desktop-app-ui--mode-menus (app window)
  "Return the menus of APP's window: its mode's own menus of the menu bar,
or else one of its commands, see `lispm-desktop-app-ui--own-menu'."
  (with-current-buffer (window-buffer window)
    (let ((bar (and (current-local-map) (keymap-lookup (current-local-map) "<menu-bar>"))))
      (or (and (keymapp bar)
               (delq nil (mapcar (lambda (item)
                                   (when-let* (((consp item))
                                               (submenu (plist-get item :submenu)))
                                     (list (intern (format "lispm-desktop-app-ui-%s-%s" app (plist-get item :label)))
                                           (plist-get item :label)
                                           (lambda ()
                                             (lispm-desktop-app-ui--in-window
                                              window (with-selected-window window (funcall submenu)))))))
                                 (with-selected-window window (lispm-desktop-popup-keymap-items bar)))))
          (lispm-desktop-app-ui--own-menu app window)))))

(defun lispm-desktop-app-ui--file-items (app window)
  "Return the items of APP's File menu: New Game, where it starts anew,
and Close Window."
  `(,@(when-let* (((window-live-p window))
                  (new (with-current-buffer (window-buffer window) (lispm-desktop-app-ui--new-command))))
        `((:label ,(if (lispm-desktop-app-ui-game-p app) (lispm-desktop-tr "New Game") (lispm-desktop-tr "New"))
           :action ,(lambda () (lispm-desktop-app-ui-call window new))
           :key ,(lispm-desktop-app-ui--key new window))
          separator))
    ,@(lispm-desktop-app-window-file-items app)))

(defun lispm-desktop-app-ui--help-items (app)
  "Return the items of APP's Help menu: its keys, what it is, and
installing what it uses beyond Emacs that is missing."
  (let ((name (lispm-desktop-app-ui-name app)))
    `((:label ,(lispm-desktop-tr "%s Keys" name) :action ,(lambda () (lispm-desktop-app-ui-show-keys app)))
      (:label ,(lispm-desktop-tr "About %s" name) :action ,(lambda () (lispm-desktop-app-ui-about app)))
      ,@(when-let* ((missing (lispm-desktop-needs-missing (lispm-desktop-app-ui-needs app) t)))
          (cons 'separator
                (mapcar (lambda (need)
                          (list :label (lispm-desktop-tr "Install %s…" (lispm-desktop-needs-name need))
                                :action (lambda () (lispm-desktop-needs-ask (list need) name))))
                        missing))))))

(defun lispm-desktop-app-ui--skin-menus (app window)
  "Return the menus APP's skin adds, see :menus, acting in WINDOW, their
titles and items translated."
  (with-current-buffer (window-buffer window)
    (mapcar (pcase-lambda (`(,title . ,items))
              (list (intern (format "lispm-desktop-app-ui-%s-%s" app title)) (lispm-desktop-tr title)
                    (lambda () (lispm-desktop-app-ui--in-window
                                window (with-selected-window window (funcall items)) t))))
            (lispm-desktop-app-ui-get :menus))))

(defun lispm-desktop-app-ui-menus (app)
  "Return the menus of installed application APP for the menu bar: File,
its own and Help, each acting in its window.
This is the :menus of an application the App Store installed."
  (let ((window (lispm-desktop-app-ui-window app)))
    `((,(intern (format "lispm-desktop-app-ui-%s-file" app)) ,(lispm-desktop-tr "File")
       ,(lambda () (lispm-desktop-app-ui--file-items app window)))
      ,@(when (window-live-p window)
          (append (lispm-desktop-app-ui--mode-menus app window)
                  (lispm-desktop-app-ui--skin-menus app window)))
      (,(intern (format "lispm-desktop-app-ui-%s-help" app)) ,(lispm-desktop-tr "Help")
       ,(lambda () (lispm-desktop-app-ui--help-items app))))))

(defun lispm-desktop-app-ui-about (app)
  "Say what application APP is, in an alert, as Mac OS 9's About boxes."
  (lispm-ui-alert 'note (lispm-desktop-app-ui-name app) `((,(lispm-desktop-tr "OK") ok default))
                  (when-let* ((description (lispm-desktop-app-ui--app-property app :description)))
                    (lispm-desktop-tr description))))

;;;; The window of keys

(defconst lispm-desktop-app-ui--key-names
  '(("<left>" . "←") ("<right>" . "→") ("<up>" . "↑") ("<down>" . "↓") ("SPC" . "Space")
    ("RET" . "Return") ("DEL" . "Delete") ("TAB" . "Tab") ("ESC" . "Esc")
    ("<return>" . "Return") ("<tab>" . "Tab") ("<backspace>" . "Delete"))
  "Keys as a key cap names them.")

(defun lispm-desktop-app-ui-key-name (keys)
  "Return KEYS, a key sequence or its description, as its key caps read."
  (mapconcat (lambda (key) (or (cdr (assoc key lispm-desktop-app-ui--key-names)) key))
             (split-string (if (stringp keys) keys (key-description keys)) " ")
             " "))

(defun lispm-desktop-app-ui--key-caps (keys)
  "Return KEYS, the key sequences of one command, as its row of the keys
window reads them: the first typed on the keyboard alone, and one that
is not, as an arrow."
  (let ((others (seq-remove #'lispm-ui-menu-keyboard-p keys)))
    (mapconcat #'lispm-desktop-app-ui-key-name
               (seq-take (seq-uniq (cons (car (or (seq-filter #'lispm-ui-menu-keyboard-p keys) others))
                                         others))
                         2)
               "  ")))

(defun lispm-desktop-app-ui--declared-keys ()
  "Return the keys of the commands the current buffer's mode declares, as
`lispm-desktop-app-ui-key-list' gives them, or nil: each command declared
with keys, as its keymap binds them, saying its :help, translated, or
else the words of its name."
  (let ((map (current-local-map)))
    (mapcan (lambda (command)
              (when-let* (((plist-get command :key))
                          (name (plist-get command :command))
                          (keys (seq-filter (lambda (keys) (seq-every-p #'lispm-desktop-app-ui--key-event-p keys))
                                            (where-is-internal name (and map (list map))))))
                (list (cons (lispm-desktop-app-ui--key-caps keys)
                            (if-let* ((help (plist-get command :help)))
                                (lispm-desktop-tr help)
                              (lispm-desktop-app-ui-command-label name))))))
            (lispm-desktop-app-ui-declared))))

(defun lispm-desktop-app-ui-key-list ()
  "Return the keys of the current buffer's application: a list of (KEYS
. WHAT), KEYS as its key caps read, from :keys, both translated (KEYS
may say a word, as \"any key\"), or those of the commands its mode
declares, or those of its keymap's commands."
  (or (mapcar (pcase-lambda (`(,keys . ,what)) (cons (lispm-desktop-tr keys) (lispm-desktop-tr what)))
              (lispm-desktop-app-ui-get :keys))
      (lispm-desktop-app-ui--declared-keys)
      (mapcar (pcase-lambda (`(,command . ,keys))
                (cons (lispm-desktop-app-ui--key-caps keys) (lispm-desktop-app-ui-command-label command)))
              (lispm-desktop-app-ui-commands))))

(define-derived-mode lispm-desktop-app-ui-keys-mode lispm-desktop-app-window-mode "Keys"
  "Major mode of an application's keys window: each key and what it does,
the whole list in sight, without a bottom saying where in it point is."
  (face-remap-add-relative 'default 'lispm-ui-list)
  (setq-local line-spacing 4
              mode-line-format (and (lispm-desktop-look-property :placards)
                                    lispm-desktop-app-ui-bottom)))

(defun lispm-desktop-app-ui--insert-keys (keys)
  "Insert KEYS, a value of `lispm-desktop-app-ui-key-list', as rows of key
caps and what they do, the caps right-aligned in a column of their own."
  (let* ((caps (mapcar (lambda (entry)
                         (mapconcat (lambda (key) (lispm-ui-bevel-button
                                                   key nil 18 'lispm-ui-small))
                                    (split-string (car entry) "  ") " "))
                       keys))
         (column (+ 12 (seq-reduce #'max (mapcar #'string-pixel-width caps) 0))))
    (insert (propertize " " 'display '(space :height (8))) "\n")
    (cl-mapc (lambda (cap entry)
               (insert (propertize " " 'display `(space :align-to (,(- column (string-pixel-width cap)))))
                       cap
                       (propertize " " 'display `(space :align-to (,(+ column 10))))
                       (cdr entry) "\n"))
             caps keys)))

(defun lispm-desktop-app-ui-show-keys (app)
  "Show the keys of application APP in a window of their own: each key cap
and what it does, as found out from its keymap."
  (interactive (list (lispm-desktop-apps-frontmost)))
  (let* ((window (or (lispm-desktop-app-ui-window app)
                     (user-error (lispm-desktop-tr "%s is not open") app)))
         (keys (with-current-buffer (window-buffer window) (lispm-desktop-app-ui-key-list)))
         (kind (intern (format "%s-keys" app)))
         (name (lispm-desktop-tr "%s Keys" (lispm-desktop-app-ui-name app)))
         (buffer (get-buffer-create (format " *%s Keys*" (or (lispm-desktop-app-ui--app-property app :name)
                                                               (capitalize (symbol-name app)))))))
    (with-current-buffer buffer
      (lispm-desktop-app-ui-keys-mode)
      (setq-local lispm-desktop-platinum-window-title
                  (lambda () (lispm-desktop-tr "%s Keys" (lispm-desktop-app-ui-name app))))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if keys
            (lispm-desktop-app-ui--insert-keys keys)
          (insert "\n  " (lispm-desktop-tr "%s is used with the mouse." (lispm-desktop-app-ui-name app)) "\n")))
      (goto-char (point-min)))
    (unless (assq kind lispm-desktop-app-window-kinds)
      (lispm-desktop-app-window-define kind :app app :name name :close #'lispm-desktop-app-window-close-box))
    (let ((frame (lispm-desktop-app-window-show kind :buffer buffer :size '(340 . 200))))
      (lispm-desktop-app-ui--fit-frame (frame-root-window frame) 16)
      frame)))

(provide 'lispm-desktop-app-ui-controls)
;;; lispm-desktop-app-ui-controls.el ends here
