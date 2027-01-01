;;; lispm-desktop-app-ui-commands.el --- Application command discovery and status  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Read application skins and command declarations, and infer missing actions or status.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-i18n)
(require 'lispm-ui-ask)
(require 'lispm-ui-menu)

;;;; What is said of an application

(defvar lispm-desktop-app-ui-skins nil
  "What is said of applications beyond what is found out: (KEY . PROPERTIES).
See `lispm-desktop-app-ui-define'.")

(defun lispm-desktop-app-ui-define (key &rest properties)
  "Describe the application of KEY with PROPERTIES; return KEY.
KEY is a major mode: its buffers, and those of the modes derived from
it, take PROPERTIES in an application's window.  It is an application's
key instead for an application whose buffer has no mode of its own, as
Pong's.  Any property may be left out; what it says is then found out
from the application.  Its words, the title, the buttons' LABELs, the
strip's label, the menus' TITLEs and items, the keys' WHATs, the status
and the page's TEXT and buttons, are in English, translated as they are
shown; a function may return them translated already:

:app      the key of the application, or a list of them, the buffers
          belong to, for :run.
:run      a function opening the application in its window, selected,
          instead of its command: for a game that would hold Emacs
          until it ends, or that sizes its board from its window.
:restore  a function opening the application again in its window,
          selected, when it was closed with its buffer kept, instead of
          showing that buffer: for one whose window holds several, as
          a mail program's mailboxes, list and message.
:size     (WIDTH . HEIGHT) in pixels, the size of its window the first
          time it opens, for one needing more room than most.
:title    the window's title, by default the application's name: a
          string, or a function returning one, called in the
          window's buffer as the window is drawn.
:status   a function returning what the window's bottom says: a string,
          a list of strings each on a placard, or nil; by default the
          score, the moves and the process state it keeps.
:buttons  the push buttons under the title bar: a list of (LABEL
          COMMAND ENABLED), LABEL a string or a function returning one,
          ENABLED a function, or left out; or a function returning such
          a list; by default the main commands its mode declares, see
          `lispm-desktop-app-ui-declared', or else its commands
          starting, pausing, undoing or updating, see
          `lispm-desktop-app-ui-button-commands'.
:label    a function returning what the strip of buttons says after
          them, or nil.
:menu     (TITLE . ITEMS) its menu when its mode has none in the menu
          bar, ITEMS a function returning items; by default one listing
          its commands, under its name, or Game for a game.
:menus    menus of its own beside those of its mode, ((TITLE . ITEMS)
          ...), ITEMS a function returning items, as a Library menu
          of things to add.
:keys     the keys its keys window lists, ((KEYS . WHAT) ...), as
          strings; by default those of the commands its mode declares,
          or else of the commands its keymap binds.
:board    its buffer drawn as an image, see
          `lispm-desktop-app-board-enable'.
:fit      non-nil when the window takes the size of what it shows, as a
          game's of its board; t for games by default.
:prose    non-nil when its text is read as prose: in the proportional
          face, wrapped at words, with margins.
:list     non-nil when it lists things, one a line: in the list face,
          the line point is on highlighted.
:cursor   nil hides the cursor.
:bottom   nil leaves the window without its bottom, where another
          window of the application's has it.
:empty    (PREDICATE TEXT BUTTONS): while PREDICATE returns non-nil in
          its buffer, the window shows TEXT and BUTTONS, a list of
          (LABEL COMMAND), instead, as an application with nothing
          to show yet; TEXT and BUTTONS may be functions returning
          them.
:setup    a function called in its buffer once it has the interface.
:installed a function called once what it needs and lacked is
          installed, as to read anew what it showed missing."
  (setf (alist-get key lispm-desktop-app-ui-skins) properties)
  key)

(defvar-local lispm-desktop-app-ui--app nil
  "The application whose window shows this buffer, once it has its interface.")

(defvar-local lispm-desktop-app-ui--owner nil
  "Application explicitly owning this buffer, or nil for foreign buffers.")

(defvar lispm-desktop-app-ui--buffers nil
  "The buffer each application's window showed last: (APP . BUFFER).")

(defvar lispm-desktop-app-ui--panes nil
  "Applications whose window held more than one pane when shown.")

(defun lispm-desktop-app-ui-app (&optional window)
  "Return the App UI key authorized for WINDOW's frame, or nil.
Pooled frames and frames without explicit `lispm-desktop-app-ui'
authorization always return nil."
  (let ((frame (window-frame window)))
    (when (and (frame-live-p frame)
               (not (frame-parameter frame 'lispm-desktop-pooled)))
      (frame-parameter frame 'lispm-desktop-app-ui))))

(defun lispm-desktop-app-ui--foreign-buffer-p (buffer)
  "Return non-nil when BUFFER is a shared, system, or editor-owned buffer."
  (or (not (buffer-live-p buffer))
      (minibufferp buffer)
      (let ((name (buffer-name buffer)))
        (or (string-prefix-p " " name)
            (member name '("*scratch*" "*Messages*" "*Agents*" "*Shells*"
                           "*GNU Emacs*" "*Completions*"))))
      (and (boundp 'lispm-desktop-conversation-buffer)
           (buffer-local-value 'lispm-desktop-conversation-buffer buffer))
      (with-current-buffer buffer
        (derived-mode-p 'lispm-chat-mode
                        'lispm-agents-work-mode
                        'lispm-desktop-agent-list-mode
                        'lispm-desktop-shells-mode
                        'lispm-desktop-editor-strip-mode
                        'lispm-ui-form-mode))))

(defun lispm-desktop-app-ui-own-buffer (buffer app)
  "Register BUFFER as explicitly owned by App UI application APP.
Foreign shared buffers (such as agent sessions or scratch buffers) are
never claimed."
  (when (and app (buffer-live-p buffer)
             (not (lispm-desktop-app-ui--foreign-buffer-p buffer)))
    (with-current-buffer buffer
      (setq lispm-desktop-app-ui--owner app))
    buffer))

(defun lispm-desktop-app-ui-buffer-owned-p (buffer app)
  "Return non-nil when BUFFER is owned by or belongs to App UI APP."
  (and app (buffer-live-p buffer)
       (not (lispm-desktop-app-ui--foreign-buffer-p buffer))
       (or (eq (buffer-local-value 'lispm-desktop-app-ui--owner buffer) app)
           (eq (buffer-local-value 'lispm-desktop-app-ui--app buffer) app)
           (let ((mode (lispm-desktop-app-ui--app-property app :mode)))
             (and mode (with-current-buffer buffer (derived-mode-p mode))))
           (with-current-buffer buffer
             (seq-some (lambda (skin)
                         (and (provided-mode-derived-p major-mode (car skin))
                              (or (eq (car skin) app)
                                  (memq app (ensure-list (plist-get (cdr skin) :app))))))
                       lispm-desktop-app-ui-skins)))))

(defun lispm-desktop-app-ui--buffer-app (&optional buffer)
  "Return the application BUFFER, by default the current one, belongs to."
  (let ((buffer (or buffer (current-buffer))))
    (or (buffer-local-value 'lispm-desktop-app-ui--owner buffer)
        (buffer-local-value 'lispm-desktop-app-ui--app buffer)
        (seq-some (lambda (win)
                    (let ((app (lispm-desktop-app-ui-app win)))
                      (and (lispm-desktop-app-ui-buffer-owned-p buffer app) app)))
                  (get-buffer-window-list buffer 'never t)))))

(defun lispm-desktop-app-ui-skin (&optional buffer)
  "Return what is said of BUFFER's application, see `lispm-desktop-app-ui-define'."
  (with-current-buffer (or buffer (current-buffer))
    (or (cdr (seq-find (lambda (skin) (provided-mode-derived-p major-mode (car skin)))
                       lispm-desktop-app-ui-skins))
        (when-let* ((app (lispm-desktop-app-ui--buffer-app)))
          (alist-get app lispm-desktop-app-ui-skins)))))

(defun lispm-desktop-app-ui--safely (function &rest arguments)
  "Return FUNCTION's value for ARGUMENTS, or nil when it signals: an
application's status and buttons are read while it is drawn, before it
may have set itself up."
  (condition-case nil (apply function arguments) (error nil)))

(defun lispm-desktop-app-ui-get (property &optional default)
  "Return PROPERTY said of the current buffer's application, or DEFAULT."
  (let ((skin (lispm-desktop-app-ui-skin)))
    (if (plist-member skin property) (plist-get skin property) default)))

(defun lispm-desktop-app-ui--app-skin (app)
  "Return what is said of application APP itself: its own skin, or one
naming it with :app."
  (or (alist-get app lispm-desktop-app-ui-skins)
      (cdr (seq-find (lambda (skin) (memq app (ensure-list (plist-get (cdr skin) :app))))
                     lispm-desktop-app-ui-skins))))

(defun lispm-desktop-app-ui-window-size (app)
  "Return the size APP's window opens at the first time, as its :size says,
or nil for the size most have."
  (plist-get (lispm-desktop-app-ui--app-skin app) :size))

(defun lispm-desktop-app-ui--app-property (app property)
  "Return PROPERTY of APP as the desktop knows it, see `lispm-desktop-apps'."
  (plist-get (alist-get app lispm-desktop-apps) property))

(defun lispm-desktop-app-ui-name (&optional app)
  "Return the name of APP, by default the current buffer's application, in
the language LispM speaks."
  (let ((app (or app (lispm-desktop-app-ui--buffer-app))))
    (if-let* ((name (lispm-desktop-app-ui--app-property app :name)))
        (lispm-desktop-tr name)
      (and app (capitalize (symbol-name app))))))

(defun lispm-desktop-app-ui-game-p (&optional app)
  "Return non-nil when APP, by default the current buffer's application,
is a game, as the App Store files it."
  (eq (lispm-desktop-app-ui--app-property (or app (lispm-desktop-app-ui--buffer-app)) :category)
      'games))

;;;; Commands found out

(defconst lispm-desktop-app-ui-unlisted-commands
  '(undefined ignore self-insert-command digit-argument negative-argument universal-argument
    describe-mode revert-buffer scroll-up-command scroll-down-command beginning-of-buffer
    end-of-buffer quit-window bury-buffer kill-current-buffer kill-this-buffer keyboard-quit
    execute-extended-command newline undo)
  "Emacs's own commands an application's keymap holds: its window's menus
and keys leave them out.")

(defconst lispm-desktop-app-ui--unlisted-events
  '(menu-bar tool-bar tab-bar header-line mode-line tab-line remap vertical-line
    vertical-scroll-bar horizontal-scroll-bar left-fringe right-fringe left-margin right-margin
    compose-last-chars)
  "Events of a keymap no key sends.")

(defun lispm-desktop-app-ui--key-event-p (event)
  "Return non-nil when EVENT is sent by a key, not the mouse nor the menu bar."
  (and (not (consp event))
       (let ((base (event-basic-type event)))
         (or (integerp base)
             (and (symbolp base)
                  (not (memq base lispm-desktop-app-ui--unlisted-events))
                  (not (string-match-p "mouse\\|wheel\\|drag\\|touch\\|pinch" (symbol-name base))))))))

(defun lispm-desktop-app-ui--prefixes (&optional app)
  "Return the prefixes naming the current buffer's application in its
commands' names, the longest first: its mode's, as tetris- in
`tetris-start-game', and APP's own, as pong- for Pong."
  (let* ((parts (split-string (string-remove-suffix "-mode" (symbol-name major-mode)) "-" t))
         (prefixes (cl-loop for i from (length parts) downto 1
                            collect (concat (string-join (seq-take parts i) "-") "-"))))
    (if-let* ((app (or app (lispm-desktop-app-ui--buffer-app))))
        (append prefixes (list (concat (symbol-name app) "-")))
      prefixes)))

(defvar lispm-desktop-app-ui--definitions (make-hash-table :test #'eq)
  "What the file of each major mode looked at defines: MODE to DEFINITIONS.")

(defun lispm-desktop-app-ui--mode-definitions ()
  "Return what the file defining the current major mode defines, as
`load-history' keeps it, or nil; looked up once a mode."
  (with-memoization (gethash major-mode lispm-desktop-app-ui--definitions)
    (when-let* ((file (symbol-file major-mode 'defun)))
      (cdr (assoc file load-history)))))

(defun lispm-desktop-app-ui--bare-name (command &optional prefixes definitions)
  "Return COMMAND's name without the prefix naming its application, or nil
when nothing names it as the current buffer's application's: no prefix of
PREFIXES, by default `lispm-desktop-app-ui--prefixes', and not defined
with the major mode, in DEFINITIONS, by default
`lispm-desktop-app-ui--mode-definitions', its first word then its prefix,
as bb- in Blackbox's `bb-romp'."
  (let ((name (symbol-name command)))
    (or (seq-some (lambda (prefix)
                    (and (string-prefix-p prefix name) (> (length name) (length prefix))
                         (substring name (length prefix))))
                  (or prefixes (lispm-desktop-app-ui--prefixes)))
        (and (member (cons 'defun command) (or definitions (lispm-desktop-app-ui--mode-definitions)))
             (string-match "\\`[^-]+-\\(.+\\)" name)
             (match-string 1 name)))))

(defvar lispm-desktop-app-ui--commands (make-hash-table :test #'eq :weakness 'key)
  "The commands found in keymaps: KEYMAP to (MODE APP . COMMANDS).
A keymap is looked through once: the strip of buttons asks at every
redisplay, and a keymap as Calendar's binds commands of many files.")

(defun lispm-desktop-app-ui-commands (&optional map)
  "Return the application's own commands MAP binds, by default the current
buffer's keymap, in its order: a list of (COMMAND KEYS...), each KEYS a key
sequence, those typed on the keyboard alone first.  Commands named for
another package are left out, as Emacs's own of `special-mode-map', and so
are those bound only to the mouse, the menu bar or a remapping; a binding
its parent keymap's shadows is not counted."
  (when-let* ((map (or map (current-local-map))))
    (let* ((app (lispm-desktop-app-ui--buffer-app))
           (cached (gethash map lispm-desktop-app-ui--commands)))
      (if (and cached (eq (car cached) major-mode) (eq (cadr cached) app))
          (cddr cached)
        (let ((commands (lispm-desktop-app-ui--find-commands map)))
          (puthash map (cons major-mode (cons app commands)) lispm-desktop-app-ui--commands)
          commands)))))

(defun lispm-desktop-app-ui--find-commands (map)
  "Look through MAP for its application's commands, see
`lispm-desktop-app-ui-commands'."
  (let ((seen (make-hash-table :test #'equal))
        (prefixes (lispm-desktop-app-ui--prefixes))
        (definitions (lispm-desktop-app-ui--mode-definitions))
        (found nil))
    (cl-labels ((walk (map prefix)
                  (map-keymap
                   (lambda (event binding)
                     (let ((keys (vconcat prefix (vector event))))
                       (when (and (not (gethash keys seen)) (lispm-desktop-app-ui--key-event-p event))
                         (puthash keys t seen)
                         (cond ((and (keymapp binding) (not (commandp binding)) (< (length prefix) 2))
                                (walk (if (symbolp binding) (indirect-function binding) binding) keys))
                               ((and (symbolp binding) (commandp binding)
                                     (not (memq binding lispm-desktop-app-ui-unlisted-commands))
                                     (lispm-desktop-app-ui--bare-name binding prefixes definitions))
                                (if-let* ((entry (assq binding found)))
                                    (setcdr entry (append (cdr entry) (list keys)))
                                  (push (list binding keys) found)))))))
                   map)))
      (walk map []))
    (mapcar (pcase-lambda (`(,command . ,keys))
              (cons command (append (seq-filter #'lispm-ui-menu-keyboard-p keys)
                                    (seq-remove #'lispm-ui-menu-keyboard-p keys))))
            (nreverse found))))

(defconst lispm-desktop-app-ui--small-words
  '("a" "an" "and" "as" "at" "by" "for" "from" "in" "of" "on" "or" "the" "to" "with")
  "Words a menu's label leaves in lower case after its first.")

(defconst lispm-desktop-app-ui--acronyms '("url" "opml" "rss" "html" "id" "mpv" "pdf")
  "Words a menu's label writes in capitals.")

(defun lispm-desktop-app-ui-label (words)
  "Return WORDS, a command's name or what is left of it, as a menu says
them: `start-game' as Start Game, `browse-url' as Browse URL."
  (string-join
   (seq-map-indexed (lambda (word index)
                      (cond ((member word lispm-desktop-app-ui--acronyms) (upcase word))
                            ((and (> index 0) (member word lispm-desktop-app-ui--small-words)) word)
                            (t (concat (upcase (substring word 0 1)) (substring word 1)))))
                    (split-string words "-+" t))
   " "))

(defun lispm-desktop-app-ui-command-label (command)
  "Return the words a menu says COMMAND in: its name without its
application's prefix, `tetris-start-game' as Start Game."
  (lispm-desktop-app-ui-label (or (lispm-desktop-app-ui--bare-name command) (symbol-name command))))

;;;; Commands declared

(defun lispm-desktop-app-ui-declared ()
  "Return the commands the current buffer's mode declares with lispm-kit,
and those the modes it derives from declare, the mode's own first: the
`lispm-kit-commands' property of each, a list of property lists, one a
command.  Of each the desktop reads :command; :key, non-nil for a
command with keys, and :help, what its keys window says of them; and
:button, the words of its push button, a string or a function
returning one, with :enabled, a function returning non-nil while the
button is enabled.  It needs not lispm-kit for that, which the
application requires."
  (seq-uniq (mapcan (lambda (mode) (copy-sequence (get mode 'lispm-kit-commands)))
                    (derived-mode-all-parents major-mode))
            (lambda (one other) (eq (plist-get one :command) (plist-get other :command)))))

(defun lispm-desktop-app-ui--declared-buttons ()
  "Return the push buttons of the main commands the current buffer's mode
declares, as :buttons says them, or nil."
  (mapcan (lambda (command)
            (when-let* ((label (plist-get command :button)))
              (list (list label (plist-get command :command) (plist-get command :enabled)))))
          (lispm-desktop-app-ui-declared)))

(defconst lispm-desktop-app-ui-button-commands
  `((,(lispm-desktop-tr-noop "New Game") . "\\`\\(?:start\\|new\\|restart\\)\\(?:-game\\)?\\'")
    (,(lispm-desktop-tr-noop "Pause") . "\\`\\(?:pause\\|toggle-pause\\)\\(?:-game\\)?\\'")
    (,(lispm-desktop-tr-noop "Undo") . "\\`\\(?:undo\\|undo-move\\|takes?-back\\|human-takes-back\\)\\'")
    (,(lispm-desktop-tr-noop "Hint") . "\\`\\(?:hint\\|suggest\\|solve-suggest\\)\\'")
    (,(lispm-desktop-tr-noop "Update") . "\\`\\(?:update\\|fetch\\|refresh\\)\\'"))
  "The push buttons an application's window holds when nothing says which:
\(LABEL . REGEXP), for the first of its commands whose name, its
application's prefix taken off, REGEXP matches.  LABEL is in English,
translated where shown.")

(defun lispm-desktop-app-ui--found-buttons ()
  "Return the push buttons found among the current buffer's commands."
  (let* ((prefixes (lispm-desktop-app-ui--prefixes))
         (definitions (lispm-desktop-app-ui--mode-definitions))
         (game (lispm-desktop-app-ui-game-p))
         (names (mapcar (pcase-lambda (`(,command . ,_))
                          (cons command (lispm-desktop-app-ui--bare-name command prefixes definitions)))
                        (lispm-desktop-app-ui-commands))))
    (delq nil (mapcar (pcase-lambda (`(,label . ,regexp))
                        (when-let* ((entry (seq-find (lambda (name) (string-match-p regexp (cdr name)))
                                                     names))
                                    (command (car entry)))
                          (list (if (and (equal label "New Game")
                                         (not game)
                                         (not (string-suffix-p "-game" (cdr entry))))
                                    (lispm-desktop-tr-noop "New")
                                  label)
                                command)))
                      lispm-desktop-app-ui-button-commands))))

(defun lispm-desktop-app-ui-buttons ()
  "Return the push buttons of the current buffer's window, as (LABEL
COMMAND ENABLED), each LABEL a string in the language LispM speaks and
ENABLED non-nil or nil."
  (let ((buttons (lispm-desktop-app-ui-get :buttons 'found)))
    (mapcar (pcase-lambda (`(,label ,command ,enabled))
              (list (if-let* ((label (if (functionp label) (lispm-desktop-app-ui--safely label) label)))
                        (lispm-desktop-tr label)
                      "…")
                    command
                    (or (null enabled) (and (lispm-desktop-app-ui--safely enabled) t))))
            (cond ((eq buttons 'found) (or (lispm-desktop-app-ui--declared-buttons)
                                           (lispm-desktop-app-ui--found-buttons)))
                  ((functionp buttons) (lispm-desktop-app-ui--safely buttons))
                  (t buttons)))))

(defun lispm-desktop-app-ui--new-command ()
  "Return the current buffer's command starting anew, or nil."
  (nth 1 (seq-find (lambda (button) (member (car button) '("New Game" "New")))
                   (lispm-desktop-app-ui--found-buttons))))

;;;; Running commands in an application's window

(defun lispm-desktop-app-ui-call (window action)
  "Run ACTION, a command or a function, in WINDOW, selected, as typed there."
  (when (window-live-p window)
    (select-window window)
    (let ((lispm-ui-in-gui-action t))
      (if (commandp action) (call-interactively action) (funcall action)))))

(defun lispm-desktop-app-ui-window (app)
  "Return the window application APP shows its buffer in, or nil."
  (when-let* ((frame (lispm-desktop-app-window-frame app)))
    (frame-selected-window frame)))

;;;; Status

(defun lispm-desktop-app-ui--number (number)
  "Return NUMBER written with commas between thousands."
  (let ((text (number-to-string number)))
    (while (string-match "\\([0-9]\\)\\([0-9]\\{3\\}\\)\\(\\'\\|,\\)" text)
      (setq text (replace-match "\\1,\\2\\3" t nil text)))
    text))

(defconst lispm-desktop-app-ui-status-variables
  `((,(lispm-desktop-tr-noop "Score %s") . "score") (,(lispm-desktop-tr-noop "Moves %s") . "moves"))
  "What an application's status says when nothing says what: (FORMAT .
NAME), for each of its variables PREFIX-NAME holding a number, FORMAT
saying the number in English, translated where shown.")

(defun lispm-desktop-app-ui--found-status ()
  "Return the status found in the current buffer: the numbers its
application keeps, see `lispm-desktop-app-ui-status-variables', and its
process state."
  (let ((prefixes (lispm-desktop-app-ui--prefixes)))
    (delq nil
          `(,@(mapcar (pcase-lambda (`(,label . ,name))
                        (seq-some (lambda (prefix)
                                    (let ((variable (intern-soft (concat prefix name))))
                                      (and variable (boundp variable) (numberp (symbol-value variable))
                                           (lispm-desktop-tr label (lispm-desktop-app-ui--number
                                                                    (symbol-value variable))))))
                                  prefixes))
                      lispm-desktop-app-ui-status-variables)
            ,(let ((process (string-trim (format-mode-line mode-line-process))))
               (unless (string-empty-p process)
                 (string-trim process "[: ]+")))))))

(defun lispm-desktop-app-ui-status ()
  "Return what the bottom of the current buffer's window says: a list of
strings, see :status, in the language LispM speaks."
  (let ((status (lispm-desktop-app-ui-get :status 'found)))
    (if (eq status 'found)
        (seq-remove (lambda (text) (or (null text) (string-empty-p text)))
                    (lispm-desktop-app-ui--safely #'lispm-desktop-app-ui--found-status))
      (mapcar #'lispm-desktop-tr
              (seq-remove (lambda (text) (or (null text) (string-empty-p text)))
                          (ensure-list (if (functionp status) (lispm-desktop-app-ui--safely status) status)))))))

(provide 'lispm-desktop-app-ui-commands)
;;; lispm-desktop-app-ui-commands.el ends here
