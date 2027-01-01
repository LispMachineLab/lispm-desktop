;;; lispm-desktop-characters.el --- Characters: an app to make them, and theirs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; LispM's characters (lispm-characters.el of LispM Agent) are someone,
;; not a session: a name, a soul, a picture, a memory and a past of their
;; own, a conversation in each place they are.  The desktop gives them
;; applications:
;;
;;   Characters   lists them, and makes, changes and deletes them, in
;;                LispM's form of a character (`lispm-character-form'),
;;                shown in a window of its own; its keys are n, RET, e
;;                and d, as its buttons are New, Talk, Change and Delete.
;;   one each     every character the user made is an application of its
;;                own, its picture its icon, in the Applications folder:
;;                opened, it shows the character's own conversation.
;;
;; The applications come and go with the characters, as LispM tells of
;; them (`lispm-character-change-functions').  A picture is no SVG, which
;; the Finder and the desktop draw large icons in, so a character's large
;; icon is an SVG holding its picture, made once.
;;
;; An application installed from the App Store with a skill is a
;; character too, of a kind (`lispm-define-app-character'): its skill is
;; its soul and its icon its picture; agents reach it by name, as @Rotom.
;; It needs no application of its own: it is one.
;;
;; LispM Agent without characters, as one older than them, leaves all
;; this out.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'image)
(require 'lispm-desktop-core)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-form)
(require 'svg)

(declare-function lispm-characters "lispm-core" ())
(declare-function lispm-get-character "lispm-core" (character &optional noerror))
(declare-function lispm-character-name "lispm-core" (character))
(declare-function lispm-character-title* "lispm-core" (character))
(declare-function lispm-character-description "lispm-core" (character))
(declare-function lispm-character-avatar "lispm-core" (character))
(declare-function lispm-character-skill "lispm-core" (character))
(declare-function lispm-character-agent "lispm-core" (character &optional root))
(declare-function lispm-character-form "lispm-characters" (&optional character))
(declare-function lispm-delete-character "lispm-characters" (character))
(declare-function lispm-define-app-character "lispm-characters" (name &rest props))
(declare-function lispm-remove-app-character "lispm-characters" (name))
(declare-function lispm-chat "lispm-chat" (agent))
(declare-function lispm-show "lispm" (agent))
(declare-function lispm-character-embedding-model "lispm-core" (character))
(declare-function lispm-character-file "lispm-core" (character))
(declare-function lispm-character-rag-add "lispm-characters" (character title content &optional keywords))
(declare-function lispm-character-generate-avatar "lispm-characters" (character &optional prompt callback))
(declare-function lispm-memory--visit "lispm-memory" (file header &optional to-change))
(declare-function lispm-desktop-app-ui-define "lispm-desktop-app-ui" (key &rest properties))
(declare-function lispm-desktop-app-ui-menus "lispm-desktop-app-ui" (app))
(declare-function lispm-desktop-finder-folder-changed "lispm-desktop-finder" (key))
(declare-function lispm-desktop-remove-alias "lispm-desktop-surface" (app))
(declare-function lispm-desktop-store--installed-skills "lispm-desktop-store" (id))
(declare-function lispm-visit-character-file "lispm-characters" (character))
(declare-function lispm-agent-character "lispm-core" (agent))
(declare-function lispm-ui-menu "lispm-ui-menu" (items &optional x y align))
(declare-function lispm-desktop-popup-frame-xy "lispm-desktop-popup" (position))
(declare-function lispm-desktop-lispm-chat-buttons "lispm-desktop-lispm" ())
(declare-function lispm-desktop-lispm-chat-status "lispm-desktop-lispm" ())
(defvar lispm-character-change-functions)
(defvar lispm-desktop-store-installed)
(defvar lispm-chat-agent)
(defvar lispm-desktop-context-menu-function)

(defvar lispm-desktop-characters-icon-directory
  (locate-user-emacs-file "lispm-desktop/character-icons/")
  "Directory of the large icons made of the characters' pictures.")

(defconst lispm-desktop-characters-buffer-name "*Characters*"
  "Name of the buffer listing the characters.")

(declare-function lispm-desktop-agent-enabled-p "lispm-desktop" ())
(defun lispm-desktop-characters-available-p ()
  "Return non-nil when LispM Agent is enabled and has characters."
  (and (or (not (fboundp 'lispm-desktop-agent-enabled-p))
           (lispm-desktop-agent-enabled-p))
       (require 'lispm-characters nil t)
       (fboundp 'lispm-character-form)))

(defun lispm-desktop-characters--people ()
  "The characters the user made: those that are no application."
  (seq-remove #'lispm-character-skill (lispm-characters)))

(defun lispm-desktop-characters--listed ()
  "The characters the Characters application lists: those the user made,
then the applications that are characters."
  (append (lispm-desktop-characters--people)
          (seq-filter #'lispm-character-skill (lispm-characters))))

;;;; Icons

(defun lispm-desktop-characters--svg-file-p (file)
  "Return non-nil when FILE is an SVG image file."
  (or (eq (image-supported-file-p file) 'svg)
      (string-suffix-p ".svg" (downcase file))))

(defun lispm-desktop-characters--large-icon (picture)
  "Return a 32-pixel SVG icon holding PICTURE, a file, framed in black.
It is written once, in `lispm-desktop-characters-icon-directory', named
after the picture, whose name changes with what it shows."
  (let* ((directory (file-name-as-directory lispm-desktop-characters-icon-directory))
         (file (expand-file-name (format "%s-%s-32.svg"
                                         (file-name-base picture)
                                         (substring (secure-hash 'md5 (expand-file-name picture)) 0 8))
                                 directory)))
    (unless (file-exists-p file)
      (make-directory directory t)
      (let* ((type (or (and (lispm-desktop-characters--svg-file-p picture) 'svg)
                       (image-supported-file-p picture)
                       'png))
             (data (with-temp-buffer
                     (set-buffer-multibyte nil)
                     (insert-file-contents-literally picture)
                     (base64-encode-string (buffer-string) t)))
             (coding-system-for-write 'utf-8))
        (with-temp-file file
          (insert (format "<svg xmlns=\"http://www.w3.org/2000/svg\" \
xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"32\" height=\"32\" viewBox=\"0 0 32 32\">\
<image x=\"1\" y=\"1\" width=\"30\" height=\"30\" preserveAspectRatio=\"xMidYMid slice\" \
xlink:href=\"data:image/%s;base64,%s\"/>\
<rect x=\"0.5\" y=\"0.5\" width=\"31\" height=\"31\" fill=\"none\" stroke=\"#000000\"/></svg>\n"
                          (pcase type ('jpeg "jpeg") ('svg "svg+xml") (_ type)) data)))))
    file))

(defun lispm-desktop-characters--icons (character)
  "Return CHARACTER's icons, (SMALL . LARGE): its picture, else a person's."
  (if-let* ((picture (lispm-character-avatar character))
            ((file-readable-p picture)))
      (cons picture (if (lispm-desktop-characters--svg-file-p picture)
                        picture
                      (lispm-desktop-characters--large-icon picture)))
    (cons 'character 'character-32)))

;;;; Each character's application

(defun lispm-desktop-characters-app (name)
  "Return the key of the application of the character NAME, a symbol."
  (intern (format "character-%s" name)))

(defun lispm-desktop-characters-talk (character)
  "Open CHARACTER's own conversation, in its application's window."
  (interactive (list (lispm-desktop-characters--read (lispm-desktop-tr "Talk to: "))))
  (let* ((character (lispm-get-character character))
         (name (lispm-character-name character)))
    (lispm-desktop-app-window-show (lispm-desktop-characters-app name)
                                   :name (lispm-character-title* character)
                                   :buffer (lispm-chat (lispm-character-agent character)))))

(defun lispm-desktop-characters--define-app (character)
  "Make CHARACTER, one the user made, an application of its own."
  (let* ((name (lispm-character-name character))
         (key (lispm-desktop-characters-app name))
         (icons (lispm-desktop-characters--icons character)))
    (lispm-desktop-define-app key
                              :name (lispm-character-title* character)
                              :icon (car icons)
                              :folder (cdr icons)
                              :description (lispm-character-description character)
                              :character name
                              :standalone t
                              :menus (lambda () (lispm-desktop-app-ui-menus key))
                              :activate (lambda () (lispm-desktop-characters-talk name))
                              :visible (lambda () (lispm-desktop-app-window-open-p key))
                              :listed-while-open t)))

(defun lispm-desktop-characters--remove-app (name)
  "Take the application of the character NAME away, its window and its alias."
  (let ((key (lispm-desktop-characters-app name)))
    (when (assq key lispm-desktop-apps)
      (lispm-desktop-app-window-close key)
      (lispm-desktop-remove-app key)
      (when (fboundp 'lispm-desktop-remove-alias)
        (lispm-desktop-remove-alias key)))))

(defun lispm-desktop-characters--changed (name change)
  "Follow the character NAME through CHANGE, `defined' or `removed'.
This is a function of `lispm-character-change-functions'."
  (let ((character (and (eq change 'defined) (lispm-get-character name t))))
    (if (and character (not (lispm-character-skill character)))
        (lispm-desktop-characters--define-app character)
      (unless character
        (lispm-desktop-app-window-close (lispm-desktop-characters-app name)))
      (lispm-desktop-characters--remove-app name))
    (when (fboundp 'lispm-desktop-finder-folder-changed)
      (lispm-desktop-finder-folder-changed 'applications))
    (lispm-desktop-characters--refresh)))

;;;; The App Store's applications

(defvar lispm-desktop-characters--apps nil
  "The applications that are characters as the desktop made them, by key.")

(defun lispm-desktop-characters--store-skill (key)
  "The name of the skill the application KEY, installed from the App Store,
came with; nil if none.  Its first, if it came with several."
  (when-let* (((fboundp 'lispm-desktop-store--installed-skills))
              (skill (car (lispm-desktop-store--installed-skills key))))
    (symbol-name (car skill))))

(defun lispm-desktop-characters--app-skill (key props)
  "The name of the skill of the application KEY, of PROPS; nil if none."
  (or (plist-get props :skill)
      (and (plist-get props :store)
           (lispm-desktop-characters--store-skill key))))

(defun lispm-desktop-characters--sync-apps ()
  "Make each application with a skill a character of its kind, and those
uninstalled characters no more.
Run from `lispm-desktop-apps-changed-hook'."
  (when (and (or (not (fboundp 'lispm-desktop-agent-enabled-p))
                 (lispm-desktop-agent-enabled-p))
             (fboundp 'lispm-define-app-character))
    (let (now)
      (pcase-dolist (`(,key . ,props) lispm-desktop-apps)
        (when-let* ((skill (lispm-desktop-characters--app-skill key props)))
          (push key now)
          (unless (memq key lispm-desktop-characters--apps)
            (lispm-define-app-character
             key :title (lispm-desktop-tr (plist-get props :name)) :skill skill
             :description (plist-get props :description)
             :avatar (ignore-errors (lispm-ui-icon-file
                                     (or (plist-get props :large-icon)
                                         (plist-get props :folder)
                                         (plist-get props :icon))))))))
      (dolist (key lispm-desktop-characters--apps)
        (unless (memq key now)
          (lispm-remove-app-character key)))
      (setq lispm-desktop-characters--apps now))))

;;;; The Characters application

(defvar-keymap lispm-desktop-characters-mode-map
  :doc "Keymap of `lispm-desktop-characters-mode'."
  "RET" #'lispm-desktop-characters-talk-here
  "n" #'lispm-desktop-characters-new
  "e" #'lispm-desktop-characters-change
  "c" #'lispm-desktop-characters-change
  "d" #'lispm-desktop-characters-delete
  "a" #'lispm-desktop-characters-add-knowledge
  "i" #'lispm-desktop-characters-generate-avatar
  "o" #'lispm-desktop-characters-open-file
  "v" #'lispm-desktop-characters-toggle-view
  "]" #'lispm-desktop-characters-next
  "[" #'lispm-desktop-characters-previous
  "M-n" #'lispm-desktop-characters-next
  "M-p" #'lispm-desktop-characters-previous
  "<right>" #'lispm-desktop-characters-right
  "<left>" #'lispm-desktop-characters-left
  "C-f" #'lispm-desktop-characters-right
  "C-b" #'lispm-desktop-characters-left
  "TAB" #'lispm-desktop-characters-next-tab
  "<backtab>" #'lispm-desktop-characters-previous-tab
  "1" #'lispm-desktop-characters-tab-all
  "2" #'lispm-desktop-characters-tab-soul
  "3" #'lispm-desktop-characters-tab-memory
  "4" #'lispm-desktop-characters-tab-knowledge
  "5" #'lispm-desktop-characters-tab-conversations
  "<down-mouse-1>" #'lispm-desktop-characters-mouse-select
  "<mouse-1>" #'lispm-desktop-characters-mouse-click
  "<double-down-mouse-1>" #'ignore
  "<double-mouse-1>" #'lispm-desktop-characters-mouse-open
  "<down-mouse-3>" #'lispm-desktop-characters-context-menu
  "<mouse-3>" #'ignore
  "g" #'lispm-desktop-characters-refresh
  "q" #'lispm-desktop-characters-close
  "M-w" #'lispm-desktop-characters-close)

(define-derived-mode lispm-desktop-characters-mode special-mode "Characters"
  "The characters LispM has, one a row, and who the one point is on is.
\\<lispm-desktop-characters-mode-map>\\[lispm-desktop-characters-talk-here] talks to \
it, or opens the conversation point is on, \\[lispm-desktop-characters-new] makes one,
\\[lispm-desktop-characters-change] changes it, \\[lispm-desktop-characters-delete] \
deletes it.

\\{lispm-desktop-characters-mode-map}"
  (setq-local revert-buffer-function (lambda (&rest _) (lispm-desktop-characters--draw))
              lispm-desktop-context-menu-function #'lispm-desktop-characters--keyboard-menu
              truncate-lines t)
  (add-hook 'post-command-hook #'lispm-desktop-characters--follow nil t)
  (add-hook 'window-size-change-functions #'lispm-desktop-characters--resized nil t))

(defvar-local lispm-desktop-characters--selected nil
  "The name of the character whose information the list shows.")

(defvar-local lispm-desktop-characters--view 'list
  "How the characters are laid out above the card: `list' or `grid'.")

(defvar-local lispm-desktop-characters--tab 'all
  "Which section of the card is shown.
One of `all', `soul', `memory', `knowledge' or `conversations'.")

(defconst lispm-desktop-characters--tabs '(all soul memory knowledge conversations)
  "The tabs of a character card, in order.")

(require 'lispm-desktop-characters-view "characters/lispm-desktop-characters-view")

(defun lispm-desktop-characters--follow ()
  "Show who the character of the row point is on is, once point moved to
another's.  Run from the list's `post-command-hook'."
  (when-let* ((name (get-text-property (point) 'lispm-desktop-characters-name))
              ((not (eq name lispm-desktop-characters--selected))))
    (lispm-desktop-characters--draw)))

(defun lispm-desktop-characters--resized (window)
  "Draw the list in WINDOW again for its width, once its width changed."
  (with-current-buffer (window-buffer window)
    (lispm-desktop-characters--draw)))

(defun lispm-desktop-characters--refresh ()
  "Draw the list of characters again, if it is there."
  (when-let* ((buffer (get-buffer lispm-desktop-characters-buffer-name)))
    (with-current-buffer buffer
      (lispm-desktop-characters--draw))))

(defun lispm-desktop-characters-refresh ()
  "Draw the list of characters again."
  (interactive)
  (lispm-desktop-characters--refresh))

(defun lispm-desktop-characters--at-point ()
  "The character of the row point is on, or whose information it is in.
An error if there is none."
  (or (when-let* ((name (or (get-text-property (point) 'lispm-desktop-characters-name)
                            lispm-desktop-characters--selected)))
        (lispm-get-character name t))
      (user-error "%s" (lispm-desktop-tr "No character here"))))

(defun lispm-desktop-characters--read (prompt)
  "Read the name of a character, with PROMPT; return it."
  (let ((titles (mapcar #'lispm-character-title* (lispm-desktop-characters--listed))))
    (unless titles
      (user-error "%s" (lispm-desktop-tr "There is no character yet")))
    (lispm-get-character (completing-read prompt titles nil t))))

(defun lispm-desktop-characters-open ()
  "Open the Characters application: the list of the characters."
  (interactive)
  (unless (lispm-desktop-characters-available-p)
    (user-error "%s" (lispm-desktop-tr "This LispM has no characters yet: update LispM Agent")))
  (lispm-desktop-app-window-show 'characters
                                 :name (lispm-desktop-tr "Characters")
                                 :buffer (lispm-desktop-characters--buffer)))

(defvar-local lispm-desktop-characters--form nil
  "Non-nil in the buffer of a form of a character the Characters app shows.")

(defun lispm-desktop-characters--form-closed ()
  "Close the window of the form of a character, its form gone."
  (lispm-desktop-form-window-closed 'character-form 'lispm-desktop-characters--form))

(defun lispm-desktop-characters--show-form (form)
  "Show FORM, the buffer of a form of a character, in its window: one at a time."
  (lispm-desktop-form-show 'character-form form 'lispm-desktop-characters--form))

(defun lispm-desktop-characters-new ()
  "Make a character, in its form."
  (interactive)
  (lispm-desktop-characters--show-form (lispm-character-form)))

(defun lispm-desktop-characters-change (&optional character)
  "Change CHARACTER, by default the one point is on, in its form."
  (interactive)
  (lispm-desktop-characters--show-form
   (lispm-character-form (or character (lispm-desktop-characters--at-point)))))

(defun lispm-desktop-characters-toggle-view ()
  "Switch the characters layout between list and avatar grid."
  (interactive)
  (setq lispm-desktop-characters--view
        (if (eq lispm-desktop-characters--view 'grid) 'list 'grid))
  (lispm-desktop-characters--draw))

(defun lispm-desktop-characters-next (&optional step)
  "Select the next character in the list or grid (or offset by STEP)."
  (interactive)
  (when-let* ((characters (lispm-desktop-characters--listed))
              (names (mapcar #'lispm-character-name characters))
              (count (length names))
              ((> count 0)))
    (let* ((current (or (get-text-property (point) 'lispm-desktop-characters-name)
                        lispm-desktop-characters--selected))
           (idx (or (seq-position names current) 0))
           (target (nth (mod (+ idx (or step 1)) count) names)))
      (setq lispm-desktop-characters--selected target)
      (goto-char (point-min))
      (lispm-desktop-characters--draw)
      (when-let* ((pos (text-property-any (point-min) (point-max)
                                          'lispm-desktop-characters-name target)))
        (goto-char pos)))))

(defun lispm-desktop-characters-previous ()
  "Select the previous character in the list or grid."
  (interactive)
  (lispm-desktop-characters-next -1))

(defun lispm-desktop-characters-right ()
  "Move to the next character tile in grid view, or forward one character."
  (interactive)
  (if (and (eq lispm-desktop-characters--view 'grid)
           (or (get-text-property (point) 'lispm-desktop-characters-name)
               (text-property-not-all (line-beginning-position) (line-end-position)
                                      'lispm-desktop-characters-name nil)))
      (lispm-desktop-characters-next 1)
    (forward-char 1)))

(defun lispm-desktop-characters-left ()
  "Move to the previous character tile in grid view, or backward one character."
  (interactive)
  (if (and (eq lispm-desktop-characters--view 'grid)
           (or (get-text-property (point) 'lispm-desktop-characters-name)
               (text-property-not-all (line-beginning-position) (line-end-position)
                                      'lispm-desktop-characters-name nil)))
      (lispm-desktop-characters-next -1)
    (backward-char 1)))

(defun lispm-desktop-characters-close ()
  "Close the Characters floating window, or quit the current window."
  (interactive)
  (if (lispm-desktop-app-window-id (selected-frame))
      (lispm-desktop-app-window-close 'characters)
    (quit-window)))

(defun lispm-desktop-characters-select-tab (tab)
  "Show TAB of the character card: `all', `soul', `memory' or `conversations'."
  (interactive)
  (when (memq tab lispm-desktop-characters--tabs)
    (setq lispm-desktop-characters--tab tab)
    (lispm-desktop-characters--draw)))

(defun lispm-desktop-characters-next-tab ()
  "Switch to the next tab of the character card."
  (interactive)
  (let* ((tabs lispm-desktop-characters--tabs)
         (pos (or (seq-position tabs lispm-desktop-characters--tab) 0)))
    (lispm-desktop-characters-select-tab (nth (mod (1+ pos) (length tabs)) tabs))))

(defun lispm-desktop-characters-previous-tab ()
  "Switch to the previous tab of the character card."
  (interactive)
  (let* ((tabs lispm-desktop-characters--tabs)
         (pos (or (seq-position tabs lispm-desktop-characters--tab) 0)))
    (lispm-desktop-characters-select-tab (nth (mod (1- pos) (length tabs)) tabs))))

(defun lispm-desktop-characters-tab-all ()
  "Show all sections of the character card."
  (interactive)
  (lispm-desktop-characters-select-tab 'all))

(defun lispm-desktop-characters-tab-soul ()
  "Show the Soul or Skill section of the character card."
  (interactive)
  (lispm-desktop-characters-select-tab 'soul))

(defun lispm-desktop-characters-tab-memory ()
  "Show the Memory section of the character card."
  (interactive)
  (lispm-desktop-characters-select-tab 'memory))

(defun lispm-desktop-characters-tab-knowledge ()
  "Show the Knowledge (RAG) section of the character card."
  (interactive)
  (lispm-desktop-characters-select-tab 'knowledge))

(defun lispm-desktop-characters-tab-conversations ()
  "Show the Conversations and Lately section of the character card."
  (interactive)
  (lispm-desktop-characters-select-tab 'conversations))

(defun lispm-desktop-characters-add-knowledge (title content &optional keywords)
  "Add a knowledge entry TITLE with CONTENT and KEYWORDS to the character at point."
  (interactive
   (list (read-string (lispm-desktop-tr "Entry title: "))
         (read-string (lispm-desktop-tr "Content: "))
         (read-string (lispm-desktop-tr "Keywords (comma-separated, optional): "))))
  (unless (fboundp 'lispm-character-rag-add)
    (user-error "%s" (lispm-desktop-tr "This LispM has no characters yet: update LispM Agent")))
  (let ((character (lispm-desktop-characters--at-point)))
    (lispm-character-rag-add character title content
                             (and keywords (not (string-blank-p keywords)) keywords))
    (lispm-desktop-characters--draw)))

(defun lispm-desktop-characters-generate-avatar ()
  "Generate an avatar picture for the character at point with ComfyUI."
  (interactive)
  (unless (fboundp 'lispm-character-generate-avatar)
    (user-error "%s" (lispm-desktop-tr "This LispM has no characters yet: update LispM Agent")))
  (lispm-character-generate-avatar (lispm-desktop-characters--at-point)))

(defun lispm-desktop-characters-open-file (&optional character)
  "Open the character file or skill manual of CHARACTER.
Defaults to the character at point."
  (interactive)
  (let* ((character (or character (lispm-desktop-characters--at-point)))
         (file (or (lispm-character-file character)
                   (and (lispm-character-skill character)
                        (plist-get (lispm-desktop-characters--skill-info character) :file)))))
    (cond
     ((and file (file-readable-p file))
      (find-file file))
     ((fboundp 'lispm-visit-character-file)
      (lispm-visit-character-file character))
     (t
      (lispm-desktop-characters-change character)))))

(defun lispm-desktop-characters-talk-here ()
  "Talk to the character point is on, or open the conversation or file point is on."
  (interactive)
  (cond
   ((get-text-property (point) 'lispm-desktop-characters-conversation)
    (let ((conversation (get-text-property (point) 'lispm-desktop-characters-conversation)))
      (if (plist-get conversation :home)
          (lispm-desktop-characters-talk lispm-desktop-characters--selected)
        (lispm-show (lispm-character-agent lispm-desktop-characters--selected
                                           (plist-get conversation :root))))))
   ((get-text-property (point) 'lispm-desktop-characters-file)
    (let* ((target (get-text-property (point) 'lispm-desktop-characters-file))
           (file (if (consp target) (car target) target))
           (pos (and (consp target) (cdr target))))
      (when (and file (file-readable-p file))
        (find-file file)
        (when (integerp pos)
          (goto-char (min pos (point-max)))))))
   (t
    (lispm-desktop-characters-talk (lispm-desktop-characters--at-point)))))

(defun lispm-desktop-characters-delete (&optional character)
  "Delete CHARACTER, by default the one point is on, once you agree."
  (interactive)
  (let ((character (or character (lispm-desktop-characters--at-point))))
    (when (yes-or-no-p (lispm-desktop-tr "Delete %s, with its memory and its past?"
                                         (lispm-character-title* character)))
      (lispm-delete-character character))))

(defun lispm-desktop-characters--press-select (event)
  "Move point to where mouse EVENT pressed and select any character there."
  (when-let* ((posn (event-start event))
              (window (posn-window posn))
              ((window-live-p window)))
    (select-window window)
    (when-let* ((pt (posn-point posn)))
      (goto-char pt)
      (when-let* ((name (get-text-property pt 'lispm-desktop-characters-name))
                  ((not (eq name lispm-desktop-characters--selected))))
        (lispm-desktop-characters--draw)))
    (and lispm-desktop-characters--selected
         (lispm-get-character lispm-desktop-characters--selected t))))

(defun lispm-desktop-characters-mouse-select (event)
  "Select the character clicked by mouse EVENT."
  (interactive "e")
  (lispm-desktop-characters--press-select event))

(defun lispm-desktop-characters-mouse-click (event)
  "Act on a single click EVENT: open a card conversation or file link, or select."
  (interactive "e")
  (lispm-desktop-characters--press-select event)
  (when (or (get-text-property (point) 'lispm-desktop-characters-conversation)
            (get-text-property (point) 'lispm-desktop-characters-file))
    (lispm-desktop-characters-talk-here)))

(defun lispm-desktop-characters-mouse-open (event)
  "Open the character or card item double-clicked by EVENT."
  (interactive "e")
  (when (lispm-desktop-characters--press-select event)
    (lispm-desktop-characters-talk-here)))

(defun lispm-desktop-characters--menu-items (&optional character)
  "Return the right-click context menu items for CHARACTER."
  (let ((character (or character
                       (and lispm-desktop-characters--selected
                            (lispm-get-character lispm-desktop-characters--selected t)))))
    `((:label ,(lispm-desktop-tr "Talk") :action lispm-desktop-characters-talk-here :key "RET"
              :enabled ,(and character t))
      (:label ,(lispm-desktop-tr "Change…") :action lispm-desktop-characters-change :key "e"
              :enabled ,(and character t))
      separator
      (:label ,(lispm-desktop-tr "Add to knowledge base") :action lispm-desktop-characters-add-knowledge :key "a"
              :enabled ,(and character t))
      (:label ,(lispm-desktop-tr "Generate avatar with ComfyUI") :action lispm-desktop-characters-generate-avatar :key "i"
              :enabled ,(and character (not (lispm-character-skill character)) t))
      (:label ,(lispm-desktop-tr "Open character file") :action lispm-desktop-characters-open-file :key "o"
              :enabled ,(and character t))
      separator
      (:label ,(lispm-desktop-tr "Switch between list and grid") :action lispm-desktop-characters-toggle-view :key "v")
      (:label ,(lispm-desktop-tr "New Character…") :action lispm-desktop-characters-new :key "n")
      (:label ,(lispm-desktop-tr "Delete…") :action lispm-desktop-characters-delete :key "d"
              :enabled ,(and character
                             (or (not (lispm-character-skill character))
                                 (and (lispm-character-file character) t)))))))

(defun lispm-desktop-characters-context-menu (event)
  "Pop up the right-click menu for the character under mouse EVENT."
  (interactive "e")
  (let ((character (lispm-desktop-characters--press-select event))
        (xy (lispm-desktop-popup-frame-xy event)))
    (lispm-ui-menu (lispm-desktop-characters--menu-items character) (car xy) (cdr xy))))

(defun lispm-desktop-characters--keyboard-menu ()
  "Pop up the right-click menu of the selected character from the keyboard."
  (let ((xy (lispm-desktop-popup-frame-xy (point))))
    (lispm-ui-menu (lispm-desktop-characters--menu-items) (car xy) (cdr xy))))

(defun lispm-desktop-characters-app-character (app)
  "Return the character associated with desktop application APP, or nil."
  (when (and app (lispm-desktop-characters-available-p))
    (or (when-let* ((name (plist-get (cdr (assq app lispm-desktop-apps)) :character)))
          (lispm-get-character name t))
        (lispm-get-character app t))))

(defun lispm-desktop-characters-app-menu-items (app)
  "Return right-click menu items for APP when it is backed by a character."
  (when-let* ((character (lispm-desktop-characters-app-character app)))
    `(,@(when (lispm-character-skill character)
          `((:label ,(lispm-desktop-tr "Talk")
                    :action ,(lambda () (interactive) (lispm-desktop-characters-talk character)))))
      (:label ,(lispm-desktop-tr "Change…")
              :action ,(lambda () (interactive) (lispm-desktop-characters-change character))))))

(defun lispm-desktop-characters-change-current ()
  "Open the configuration form for the character of the current chat buffer."
  (interactive)
  (if-let* ((agent (bound-and-true-p lispm-chat-agent))
            (name (and (fboundp 'lispm-agent-character) (lispm-agent-character agent)))
            (character (lispm-get-character name t)))
      (lispm-desktop-characters-change character)
    (user-error "%s" (lispm-desktop-tr "No character here"))))

(defun lispm-desktop-characters--chat-buttons ()
  "Toolbar buttons for `lispm-chat-mode', adding `Change…' in a character's chat."
  (let ((base (when (fboundp 'lispm-desktop-lispm-chat-buttons)
                (lispm-desktop-lispm-chat-buttons))))
    (if (and (bound-and-true-p lispm-chat-agent)
             (fboundp 'lispm-agent-character)
             (lispm-agent-character lispm-chat-agent))
        (append base `((,(lispm-desktop-tr-noop "Change…") lispm-desktop-characters-change-current)))
      base)))

;;;; Setting up

(defun lispm-desktop-characters--define-skins ()
  "Say what the Characters window and each character's window are like."
  (lispm-desktop-app-ui-define
   'lispm-desktop-characters-mode
   :title (lambda () (lispm-desktop-tr "Characters"))
   :list t
   :buttons `((,(lispm-desktop-tr-noop "New…") lispm-desktop-characters-new)
              (,(lispm-desktop-tr-noop "Talk") lispm-desktop-characters-talk-here)
              (,(lispm-desktop-tr-noop "Change…") lispm-desktop-characters-change)
              (,(lispm-desktop-tr-noop "Delete…") lispm-desktop-characters-delete))
   :keys `(("n" . ,(lispm-desktop-tr-noop "Make a character"))
           ("Return" . ,(lispm-desktop-tr-noop "Talk to the character"))
           ("e" . ,(lispm-desktop-tr-noop "Change the character"))
           ("d" . ,(lispm-desktop-tr-noop "Delete the character"))
           ("a" . ,(lispm-desktop-tr-noop "Add to knowledge base"))
           ("i" . ,(lispm-desktop-tr-noop "Generate avatar with ComfyUI"))
           ("o" . ,(lispm-desktop-tr-noop "Open character file"))
           ("v" . ,(lispm-desktop-tr-noop "Switch between list and grid"))
           ("Tab" . ,(lispm-desktop-tr-noop "Next card tab"))
           ("g" . ,(lispm-desktop-tr-noop "Draw the list again")))
   :empty `(,(lambda () (null (lispm-desktop-characters--listed)))
            ,(lispm-desktop-tr-noop "No characters yet.  A character is someone: a name, \
a soul, a picture, a memory and a past of its own, whom you and every agent reach by name, as @Ada.")
            ((,(lispm-desktop-tr-noop "New Character…") lispm-desktop-characters-new))))
  ;; A character's window shows its conversation, wrapped at words as
  ;; LispM's chat wraps it, not cut off as an application's lines are.
  (lispm-desktop-app-ui-define
   'lispm-chat-mode
   :setup #'lispm-desktop-characters--wrap
   :buttons #'lispm-desktop-characters--chat-buttons
   :status #'lispm-desktop-lispm-chat-status))

(defun lispm-desktop-characters--wrap ()
  "Wrap the lines of the conversation in this buffer at words, as LispM's
chat does, where a character's window shows it."
  (setq-local truncate-lines nil)
  (visual-line-mode 1))

(declare-function lispm-ui-form-title "lispm-ui-form" (&optional buffer))
(declare-function lispm-ui-form-geometry "lispm-ui-form" (&optional buffer))

(defun lispm-desktop-setup-characters ()
  "Give LispM's characters their applications, if LispM has characters."
  (when (lispm-desktop-characters-available-p)
    (lispm-desktop-app-window-define 'characters
                                     :name (lispm-desktop-tr-noop "Characters")
                                     :size '(600 . 620)
                                     :documents 'keep
                                     :app-ui 'characters
                                     :close #'lispm-desktop-app-window-close-box)
    (lispm-desktop-app-window-define 'character-form
                                     :app 'characters
                                     :name (lispm-desktop-tr-noop "Character")
                                     :size '(560 . 720)
                                     :documents 'keep
                                     :app-ui nil
                                     :pool nil
                                     :close #'lispm-desktop-app-window-close-box)
    (lispm-desktop-define-app 'characters
                              :name (lispm-desktop-tr-noop "Characters")
                              :icon 'characters
                              :folder 'characters-32
                              :description (lispm-desktop-tr-noop "Make characters: someone, with a \
soul, a picture, a memory and a past of their own, whom you and every agent reach by name.")
                              :standalone t
                              :menus (lambda () (lispm-desktop-app-ui-menus 'characters))
                              :activate #'lispm-desktop-characters-open
                              :visible (lambda () (lispm-desktop-app-window-open-p 'characters))
                              :listed-while-open t)
    (with-eval-after-load 'lispm-desktop-app-ui
      (lispm-desktop-characters--define-skins))
    (add-hook 'lispm-character-change-functions #'lispm-desktop-characters--changed)
    (add-hook 'lispm-desktop-apps-changed-hook #'lispm-desktop-characters--sync-apps)
    (dolist (character (lispm-desktop-characters--people))
      (lispm-desktop-characters--define-app character))
    (lispm-desktop-characters--sync-apps)))

(provide 'lispm-desktop-characters)
;;; lispm-desktop-characters.el ends here
