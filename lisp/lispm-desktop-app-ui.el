;;; lispm-desktop-app-ui.el --- The applications' interface  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-desktop
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

;; The App Store's applications are Emacs packages, written for Emacs's
;; own windows: a buffer named between stars, a mode line, keys learnt
;; from C-h m, questions in the echo area.  In their windows on the
;; desktop each of them gets the desktop's interface instead, the same
;; for all:
;;
;;   title      the application's name, as the App Store lists it, and
;;              its icon
;;   buttons    a strip under the title bar holding push buttons for its
;;              main commands: New Game, Pause, Update
;;   status     what it has to report, on placards along the window's
;;              bottom: the score, the date, what is playing
;;   menus      its own menus in the menu bar, or one listing its
;;              commands with their keys, and a Help menu opening the
;;              window of its keys
;;   questions  asked in alerts, as Mac OS 9's applications asked theirs
;;   window     no line numbers, fringes nor wrapped lines; a game's
;;              window takes the size of its board; the arrows it binds
;;              also on C-f, C-b, C-n and C-p, as the HHKB has none
;;   needs      the programs, libraries and applications it uses beyond
;;              Emacs, as its catalog declares them: one missing, an
;;              alert offers to install it as the application opens, and
;;              its Help menu does, see lispm-desktop-needs.el
;;
;; All of it is found out from the application itself, from its mode's
;; keymap, menus and variables, so an application nobody described gets
;; it all the same.  An application declaring its commands with
;; lispm-kit (https://github.com/LispMachineLab/lispm-kit) says which
;; are its main commands and what its keys do: its buttons and keys
;; window are made of that, read from its mode's `lispm-kit-commands'
;; property, plain data the desktop reads without lispm-kit.  What
;; cannot be found out is said with
;; `lispm-desktop-app-ui-define': the buttons and status an application
;; would rather have, its board drawn as an image
;; (lispm-desktop-app-board.el), a page shown while it has nothing to
;; show.  Emacs's games are described in lispm-desktop-app-games.el, the
;; App Store's other applications in lispm-desktop-app-skins.el; a
;; package of the App Store may describe itself the same way.
;;
;; What an application says of itself here, its title, buttons, status,
;; menus, keys and pages, is in English, translated as it is shown, see
;; lispm-desktop-i18n.el: words of its own that no catalog holds show as
;; they are.
;;
;; `lispm-desktop-app-ui-audit' opens every application installed in
;; turn and reports what of this it finds missing.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-popup)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-app-board)
(require 'lispm-desktop-needs)
(require 'lispm-desktop-i18n)
(require 'lispm-ui-ask)
(require 'lispm-desktop-app-ui-commands "app-ui/lispm-desktop-app-ui-commands")
(require 'lispm-desktop-app-ui-controls "app-ui/lispm-desktop-app-ui-controls")

(defvar evil-emacs-state-cursor)
(defvar evil-normal-state-cursor)

;;;; Questions

(defun lispm-desktop-app-ui--question (prompt)
  "Return PROMPT as an alert asks it, without its (y or n)."
  (string-trim (replace-regexp-in-string "(\\(?:y or n\\|yes or no\\)) *\\'" ""
                                         (string-trim (substring-no-properties prompt)))))

(defun lispm-desktop-app-ui-ask (prompt)
  "Ask PROMPT in an alert with Yes and No; return non-nil for Yes.
The alert is over the window asking, or over the screen while that
window is not shown yet, as when a game asks before its first board."
  (let ((frame (selected-frame)))
    (with-selected-frame (if (frame-visible-p frame) frame (lispm-desktop-apps-screen))
      (eq t (lispm-ui-alert 'caution (lispm-desktop-app-ui--question prompt)
                            `((,(lispm-desktop-tr "Yes") t default ?y ?Y)
                              (,(lispm-desktop-tr "No") no cancel ?n ?N)))))))

(defun lispm-desktop-app-ui--asking (ask prompt &rest arguments)
  "Ask PROMPT in an alert when an application's window asks it, else as ASK
does with ARGUMENTS.  This is the advice of `y-or-n-p' and `yes-or-no-p'."
  (if (and (lispm-desktop-app-ui-app) (stringp prompt) (not executing-kbd-macro)
           (lispm-ui-popup-available-p))
      (lispm-desktop-app-ui-ask prompt)
    (apply ask prompt arguments)))

;;;; Fitting a window to what it shows

(defun lispm-desktop-app-ui-fit-p ()
  "Return non-nil when the current buffer's window takes the size of what
it shows: as :fit says, by default for a game, but for one read as prose."
  (lispm-desktop-app-ui-get :fit (and (lispm-desktop-app-ui-game-p) (not (lispm-desktop-app-ui-get :prose)))))

(defun lispm-desktop-app-ui--fit-frame (window &optional padding)
  "Size WINDOW's floating window to what WINDOW shows, with its strip and
bottom, PADDING pixels more each way.  A window holding several, or
rolled up, is left."
  (let ((frame (window-frame window))
        (padding (or padding 0)))
    (when (and (window-live-p window)
               (not (lispm-desktop-app-window-rolled-p frame))
               (null (cdr (window-list frame 'never))))
      (pcase-let ((`(,width . ,height) (window-text-pixel-size window nil nil 4000 4000 t))
                  (board (lispm-desktop-app-board-size (window-buffer window))))
        ;; A board is centred in its window, which the text's width counts.
        (let ((width (+ (if board (car board) width) padding
                        (- (window-pixel-width window) (window-body-width window t))))
              (height (+ height 2 padding)))
          (unless (and (= width (frame-text-width frame)) (= height (frame-text-height frame)))
            (if (lispm-desktop-tty-p frame)
                (set-frame-size frame (max 25 width) (max 6 height) t)
              (set-frame-size frame (max 200 width) (max 100 height) t))
            (lispm-desktop-platinum-frame-update frame)
            (lispm-desktop-apps-keep-on-desktop frame)))))))

(defun lispm-desktop-app-ui-fit (&optional window)
  "Size WINDOW's floating window, by default the selected one's, to what
WINDOW shows, with its strip and bottom, as Mac OS 9 sized a game's
window to its board; WINDOW is an application's."
  (let ((window (or window (selected-window))))
    (when (lispm-desktop-app-ui-app window)
      (lispm-desktop-app-ui--fit-frame window))))

(defun lispm-desktop-app-ui--fit-if-current (window generation)
  "Fit WINDOW only when its frame is still active at GENERATION."
  (when (and (window-live-p window)
             (let ((frame (window-frame window)))
               (and (frame-live-p frame)
                    (not (frame-parameter frame 'lispm-desktop-pooled))
                    (eql (frame-parameter frame 'lispm-desktop-app-ui-generation)
                         generation))))
    (lispm-desktop-app-ui-fit window)))

(defun lispm-desktop-app-ui--fit-board (buffer)
  "Fit the windows showing BUFFER's board, drawn at another size, when
their application's windows fit what they show.
This is one of `lispm-desktop-app-board-resized-functions'."
  (dolist (window (get-buffer-window-list buffer 'never t))
    (when (and (lispm-desktop-app-ui-app window)
               (with-current-buffer buffer (lispm-desktop-app-ui-fit-p)))
      (let ((gen (frame-parameter (window-frame window)
                                  'lispm-desktop-app-ui-generation)))
        (run-at-time 0 nil #'lispm-desktop-app-ui--fit-if-current window gen)))))

;;;; Pages while there is nothing to show

(defvar-local lispm-desktop-app-ui--page nil
  "The overlay showing the current buffer's page while it has nothing to show.")

(defvar-local lispm-desktop-app-ui--page-focused 0
  "Zero-based index of the focused button on the current buffer's `:empty' page.")

(defun lispm-desktop-app-ui--empty-buttons ()
  "Return the active `:empty' page buttons ((LABEL COMMAND) ...), or nil."
  (when-let* ((empty (lispm-desktop-app-ui-get :empty)))
    (pcase-let ((`(,predicate ,_ ,buttons) empty))
      (when (ignore-errors (funcall predicate))
        (if (functionp buttons) (funcall buttons) buttons)))))

(defun lispm-desktop-app-ui--page-active-p ()
  "Return non-nil when the current buffer shows an `:empty' page with buttons."
  (and lispm-desktop-app-ui--page
       (overlay-buffer lispm-desktop-app-ui--page)
       (consp (lispm-desktop-app-ui--empty-buttons))))

(defun lispm-desktop-app-ui--page-button (label command &optional default focused)
  "Return a push button reading LABEL that runs COMMAND, for a page.
DEFAULT rings it as the default button; FOCUSED adds the keyboard focus ring."
  (let ((map (make-sparse-keymap))
        (run (lambda (event)
               (interactive "e")
               (lispm-desktop-app-ui-call (posn-window (event-start event)) command))))
    (keymap-set map "<down-mouse-1>" #'ignore)
    (keymap-set map "<mouse-1>" run)
    (propertize (lispm-ui-push-button label :default default :focused focused :pad 5)
                'keymap map 'mouse-face nil
                'help-echo (let ((keys (where-is-internal command nil t)))
                             (if keys (lispm-desktop-tr "%s (%s)" label (key-description keys)) label)))))

(defun lispm-desktop-app-ui--page (text buttons)
  "Return the page saying TEXT over BUTTONS, centred in the window; TEXT
and the buttons' labels are in English, translated here, TEXT's lines
broken where it says."
  (let* ((count (length buttons))
         (focused (if (> count 0)
                      (mod (or lispm-desktop-app-ui--page-focused 0) count)
                    0))
         (index -1)
         (centre (lambda (string)
                   (concat (propertize " " 'display
                                       `(space :align-to (- center (0.5 . (,(string-pixel-width string))))))
                           string "\n"))))
    (concat (propertize " " 'display '(space :height (60))) "\n"
            (mapconcat (lambda (line) (funcall centre (propertize line 'face 'lispm-ui-list)))
                       (split-string (lispm-desktop-tr text) "\n") "")
            (propertize " " 'display '(space :height (16))) "\n"
            (funcall centre (mapconcat (pcase-lambda (`(,label ,command))
                                         (cl-incf index)
                                         (lispm-desktop-app-ui--page-button
                                          (lispm-desktop-tr label) command
                                          (= index focused)
                                          (and (> count 1) (= index focused))))
                                       buttons
                                       (propertize " " 'display '(space :width (12))))))))

(defun lispm-desktop-app-ui-page-press ()
  "Activate the focused push button on the current buffer's `:empty' page."
  (interactive)
  (when-let* ((buttons (lispm-desktop-app-ui--empty-buttons))
              (count (length buttons))
              ((> count 0))
              (entry (nth (mod (or lispm-desktop-app-ui--page-focused 0) count) buttons))
              (command (nth 1 entry)))
    (if-let* ((window (get-buffer-window (current-buffer) t)))
        (lispm-desktop-app-ui-call window command)
      (let ((lispm-ui-in-gui-action t))
        (if (commandp command) (call-interactively command) (funcall command))))))

(defun lispm-desktop-app-ui-page-next-button (&optional step)
  "Move keyboard focus across the current buffer's `:empty' page buttons by STEP."
  (interactive)
  (when-let* ((buttons (lispm-desktop-app-ui--empty-buttons))
              (count (length buttons))
              ((> count 0)))
    (setq lispm-desktop-app-ui--page-focused
          (mod (+ (or lispm-desktop-app-ui--page-focused 0) (or step 1)) count))
    (lispm-desktop-app-ui--refresh-page)))

(defun lispm-desktop-app-ui-page-previous-button ()
  "Move keyboard focus to the previous button on the current `:empty' page."
  (interactive)
  (lispm-desktop-app-ui-page-next-button -1))

(defun lispm-desktop-app-ui-actions ()
  "Trigger or pop up a keyboard menu of the window's strip or `:empty' buttons."
  (interactive)
  (let* ((window (selected-window))
         (empty (mapcar (pcase-lambda (`(,label ,command))
                          (list (lispm-desktop-tr label) command t))
                        (lispm-desktop-app-ui--empty-buttons)))
         (buttons (seq-filter (lambda (btn) (nth 2 btn))
                              (or empty (lispm-desktop-app-ui-buttons)))))
    (cond
     ((null buttons)
      (user-error "No actions in this window"))
     ((null (cdr buttons))
      (lispm-desktop-app-ui-call window (nth 1 (car buttons))))
     (t
      (let ((items (mapcar (pcase-lambda (`(,label ,command ,_))
                             (list :label label
                                   :key (lispm-desktop-app-ui--key command window)
                                   :action (lambda () (lispm-desktop-app-ui-call window command))))
                           buttons)))
        (lispm-ui-menu items 24 24))))))

(defun lispm-desktop-app-ui--refresh-page ()
  "Show the current buffer's page while its application has nothing to
show, see :empty, and its text again once it has."
  (when-let* ((empty (lispm-desktop-app-ui-get :empty)))
    (pcase-let ((`(,predicate ,text ,buttons) empty))
      (if (ignore-errors (funcall predicate))
          (let ((page (lispm-desktop-app-ui--page (if (functionp text) (funcall text) text)
                                                  (if (functionp buttons) (funcall buttons) buttons))))
            (unless (and lispm-desktop-app-ui--page (overlay-buffer lispm-desktop-app-ui--page))
              (setq lispm-desktop-app-ui--page (make-overlay (point-min) (point-max) nil nil t))
              (overlay-put lispm-desktop-app-ui--page 'invisible t))
            (unless (equal-including-properties page (overlay-get lispm-desktop-app-ui--page 'before-string))
              (overlay-put lispm-desktop-app-ui--page 'before-string page))
            (move-overlay lispm-desktop-app-ui--page (point-min) (point-max)))
        (when lispm-desktop-app-ui--page
          (delete-overlay lispm-desktop-app-ui--page)
          (setq lispm-desktop-app-ui--page nil))))))

(defun lispm-desktop-app-ui--page-changed (&rest _)
  "Show the page again or take it away once the buffer's change is done:
an application also writes its buffer from timers and processes, as
EMMS its library once read.  This is an `after-change-functions' function."
  (let ((buffer (current-buffer)))
    (run-at-time 0 nil (lambda ()
                         (when (buffer-live-p buffer)
                           (with-current-buffer buffer
                             (lispm-desktop-app-ui--refresh-page)))))))

;;;; The window's bottom

(defun lispm-desktop-app-ui--bottom-right ()
  "Return the right of an application's window's bottom, its grow box,
aligned to the right edge."
  (let ((right (lispm-desktop-platinum-mode-line-right)))
    (concat (propertize " " 'display `(space :align-to (- right (,(string-pixel-width right)))))
            right)))

(defconst lispm-desktop-app-ui-bottom
  '((:eval (lispm-desktop-platinum-mode-line-left))
    (:eval (lispm-desktop-app-ui--bottom-right)))
  "The bottom of an application's window: its placards on the left, its
grow box on the right.  Aligned without `mode-line-format-right-align',
which reads the buffer's own mode line, as Calendar's, a string.")

(defun lispm-desktop-app-ui--bottom-p ()
  "Return non-nil when the current buffer's window has its bottom:
as :bottom says, by default t, or always when the look puts window
controls on bottom placards."
  (or (lispm-desktop-app-ui-get :bottom t)
      (and (lispm-desktop-look-property :placards) t)))

;;;; Giving buffers the interface

(defconst lispm-desktop-app-ui--letters
  '(("<left>" . "C-b") ("<right>" . "C-f") ("<up>" . "C-p") ("<down>" . "C-n"))
  "The arrows, and the letters doing their work on the HHKB.")

(defconst lispm-desktop-app-ui--emacs-motions
  '(forward-char backward-char next-line previous-line right-char left-char)
  "Emacs's own commands of the arrows and their letters.")

(defun lispm-desktop-app-ui--page-binding (command)
  "Return a conditional key binding running COMMAND only on an `:empty' page."
  `(menu-item "" ,command :filter ,(lambda (cmd) (and (lispm-desktop-app-ui--page-active-p) cmd))))

(defun lispm-desktop-app-ui--letters-map ()
  "Return a keymap giving C-b, C-f, C-p and C-n the commands the current
buffer's application gives the arrows, where it gives none to the letters,
plus `:empty' page button keys and strip actions."
  (let ((map (make-sparse-keymap))
        (local (current-local-map)))
    (when local
      (pcase-dolist (`(,arrow . ,letter) lispm-desktop-app-ui--letters)
        (let ((command (keymap-lookup local arrow))
              (own (keymap-lookup local letter)))
          (when (and (commandp command) (symbolp command)
                     (not (memq command lispm-desktop-app-ui--emacs-motions))
                     (or (null own) (memq own lispm-desktop-app-ui--emacs-motions)))
            (keymap-set map letter command)))))
    (keymap-set map "RET" (lispm-desktop-app-ui--page-binding #'lispm-desktop-app-ui-page-press))
    (keymap-set map "SPC" (lispm-desktop-app-ui--page-binding #'lispm-desktop-app-ui-page-press))
    (keymap-set map "TAB" (lispm-desktop-app-ui--page-binding #'lispm-desktop-app-ui-page-next-button))
    (keymap-set map "<backtab>" (lispm-desktop-app-ui--page-binding #'lispm-desktop-app-ui-page-previous-button))
    (keymap-set map "<right>" (lispm-desktop-app-ui--page-binding #'lispm-desktop-app-ui-page-next-button))
    (keymap-set map "<left>" (lispm-desktop-app-ui--page-binding #'lispm-desktop-app-ui-page-previous-button))
    (keymap-set map "C-c RET" #'lispm-desktop-app-ui-actions)
    (keymap-set map "M-RET" #'lispm-desktop-app-ui-actions)
    map))

(defvar-local lispm-desktop-app-ui--saved-locals nil
  "Saved buffer-local state recorded before `lispm-desktop-app-ui-mode' setup.
Each entry is `(VAR LOCAL-P VALUE)' so teardown restores exact prior state.")

(defvar-local lispm-desktop-app-ui--face-remaps nil
  "Face-remap cookies installed by `lispm-desktop-app-ui-mode'.")

(defun lispm-desktop-app-ui--save-local (var)
  "Record VAR's current buffer-local binding once before App UI mutates it."
  (unless (assq var lispm-desktop-app-ui--saved-locals)
    (push (list var (local-variable-p var) (and (boundp var) (symbol-value var)))
          lispm-desktop-app-ui--saved-locals)))

(defun lispm-desktop-app-ui--teardown-buffer ()
  "Revert buffer-local state, hooks, overlays, and remaps installed by App UI."
  (remove-hook 'post-command-hook #'lispm-desktop-app-ui--refresh-page t)
  (remove-hook 'after-change-functions #'lispm-desktop-app-ui--page-changed t)
  (when lispm-desktop-app-ui--page
    (delete-overlay lispm-desktop-app-ui--page)
    (setq lispm-desktop-app-ui--page nil))
  (dolist (cookie lispm-desktop-app-ui--face-remaps)
    (face-remap-remove-relative cookie))
  (setq lispm-desktop-app-ui--face-remaps nil)
  (setq-local minor-mode-overriding-map-alist
              (assq-delete-all 'lispm-desktop-app-ui-mode
                               (copy-sequence minor-mode-overriding-map-alist)))
  (pcase-dolist (`(,var ,was-local ,old-val) lispm-desktop-app-ui--saved-locals)
    (if was-local
        (set (make-local-variable var) old-val)
      (kill-local-variable var)))
  (setq lispm-desktop-app-ui--saved-locals nil
        lispm-desktop-app-ui--app nil))

(define-minor-mode lispm-desktop-app-ui-mode
  "The interface of an application's buffer in its window on the desktop.
See lispm-desktop-app-ui.el.  It is turned on in each buffer an
installed application's window owns."
  :lighter nil
  (if lispm-desktop-app-ui-mode
      (lispm-desktop-app-ui--set-up-buffer)
    (lispm-desktop-app-ui--teardown-buffer)))

(defun lispm-desktop-app-ui--list-header ()
  "Name a tabulated list's columns in its buffer, as Emacs does where it
has no header line: the window's strip of buttons takes the header line
that would name them.  A list printed already gets them over it, the
windows on its first line left there; one printed later prints them."
  (when (and (derived-mode-p 'tabulated-list-mode)
             tabulated-list-use-header-line
             (> (length tabulated-list-format) 0)
             (lispm-desktop-app-ui--strip-p))
    (setq-local tabulated-list-use-header-line nil)
    (tabulated-list-init-header)
    (when (text-property-not-all (point-min) (point-max) 'tabulated-list-id nil)
      (let ((first (save-excursion (tabulated-list-print-fake-header) (point))))
        (when (= (point) (point-min))
          (goto-char first))
        (dolist (window (get-buffer-window-list nil nil t))
          (when (= (window-point window) (point-min))
            (set-window-point window first)))))))

(defun lispm-desktop-app-ui--resolve-title (app buffer)
  "Return the presentation title for BUFFER in App UI application APP."
  (with-current-buffer buffer
    (let* ((skin (or (lispm-desktop-app-ui-skin buffer)
                     (lispm-desktop-app-ui--app-skin app)))
           (title (plist-get skin :title)))
      (cond ((functionp title)
             (or (lispm-desktop-app-ui--safely title)
                 (lispm-desktop-app-ui-name app)))
            (title (lispm-desktop-tr title))
            (t (lispm-desktop-app-ui-name app))))))

(defun lispm-desktop-app-ui--set-up-buffer ()
  "Give the current owned buffer its application's content interface."
  (when (bound-and-true-p display-line-numbers-mode)
    (display-line-numbers-mode -1))
  (dolist (var '(lispm-desktop-platinum-window-title
                 lispm-desktop-platinum-window-icon
                 lispm-desktop-platinum-info
                 show-trailing-whitespace
                 indicate-empty-lines
                 truncate-lines
                 line-spacing
                 word-wrap-by-category
                 cursor-type
                 evil-emacs-state-cursor
                 evil-normal-state-cursor))
    (lispm-desktop-app-ui--save-local var))
  (let ((app lispm-desktop-app-ui--app))
    (setq-local lispm-desktop-platinum-window-title
                (lambda () (lispm-desktop-app-ui--resolve-title app (current-buffer)))
                lispm-desktop-platinum-window-icon
                (when-let* ((icon (lispm-desktop-app-ui--app-property app :icon)))
                  (lispm-ui-icon icon))
                lispm-desktop-platinum-info #'lispm-desktop-app-ui-status
                show-trailing-whitespace nil
                indicate-empty-lines nil
                minor-mode-overriding-map-alist
                (cons (cons 'lispm-desktop-app-ui-mode (lispm-desktop-app-ui--letters-map))
                      (assq-delete-all 'lispm-desktop-app-ui-mode
                                       (copy-sequence minor-mode-overriding-map-alist)))))
  (cond ((lispm-desktop-app-ui-get :prose)
         (visual-line-mode 1)
         (push (face-remap-add-relative 'default 'variable-pitch)
               lispm-desktop-app-ui--face-remaps)
         ;; Lines of Chinese and Japanese break between characters.
         (setq-local line-spacing 0.3
                     word-wrap-by-category t))
        (t
         (visual-line-mode -1)
         (setq-local truncate-lines t)))
  (when (lispm-desktop-app-ui-get :list)
    (push (face-remap-add-relative 'default 'lispm-ui-list)
          lispm-desktop-app-ui--face-remaps)
    (setq-local line-spacing 4)
    (hl-line-mode 1))
  (lispm-desktop-app-ui--list-header)
  (unless (lispm-desktop-app-ui-get :cursor t)
    (setq-local cursor-type nil
                evil-emacs-state-cursor '(nil)
                evil-normal-state-cursor '(nil)))
  (when-let* ((board (lispm-desktop-app-ui-get :board)))
    (lispm-desktop-app-board-enable board))
  (when (lispm-desktop-app-ui-get :empty)
    (add-hook 'post-command-hook #'lispm-desktop-app-ui--refresh-page nil t)
    (add-hook 'after-change-functions #'lispm-desktop-app-ui--page-changed nil t)
    (lispm-desktop-app-ui--refresh-page))
  (when-let* ((setup (lispm-desktop-app-ui-get :setup)))
    (funcall setup)))

(defun lispm-desktop-app-ui--dress-window-presentation (window app owned)
  "Apply window-scoped presentation for APP on WINDOW.
Does not mutate foreign buffers when OWNED is nil."
  (let* ((frame (window-frame window))
         (buffer (window-buffer window)))
    (set-window-fringes window 0 0)
    (set-window-parameter
     window 'lispm-desktop-platinum-window-title
     (if owned
         (lambda (win)
           (when (window-live-p win)
             (lispm-desktop-app-ui--resolve-title app (window-buffer win))))
       nil))
    (with-current-buffer buffer
      (set-window-parameter window 'mode-line-format
                            (if (and owned (lispm-desktop-app-ui--bottom-p))
                                lispm-desktop-app-ui-bottom
                              'none))
      (set-window-parameter window 'header-line-format
                            (and owned (lispm-desktop-app-ui--strip-p)
                                 '(:eval (lispm-desktop-app-ui-strip))))
      (when (and owned (lispm-desktop-app-ui-get :prose))
        (set-window-margins window 2 2))
      (when (and owned (lispm-desktop-app-ui-fit-p)
                 (not (frame-parameter frame 'lispm-desktop-app-ui-fitted)))
        (set-frame-parameter frame 'lispm-desktop-app-ui-fitted t)
        (let ((gen (frame-parameter frame 'lispm-desktop-app-ui-generation)))
          (run-at-time 0 nil #'lispm-desktop-app-ui--fit-if-current window gen))))))

(defun lispm-desktop-app-ui-dress (window)
  "Reconcile App UI presentation on WINDOW and dress its buffer only if owned.
Foreign buffers displayed in an app frame are never claimed or mutated."
  (when-let* ((app (lispm-desktop-app-ui-app window))
              ((not (window-minibuffer-p window)))
              (buffer (window-buffer window))
              ((not (eq buffer (lispm-desktop-app-window-blank)))))
    (let ((owned (lispm-desktop-app-ui-buffer-owned-p buffer app)))
      (when owned
        (with-current-buffer buffer
          (unless (and lispm-desktop-app-ui-mode (eq lispm-desktop-app-ui--app app))
            (setq lispm-desktop-app-ui--app app)
            (lispm-desktop-app-ui-mode 1))
          (let* ((frame (window-frame window))
                 (windows (window-list frame 'never)))
            (when (cdr windows)
              (cl-pushnew app lispm-desktop-app-ui--panes))
            (when (and (eq window (frame-selected-window frame))
                       (or (not (window-dedicated-p window))
                           (seq-every-p #'window-dedicated-p windows)))
              (setf (alist-get app lispm-desktop-app-ui--buffers) buffer)))
          ;; The global mode numbering lines turns it on again with every
          ;; major mode, after this buffer's set up.
          (when (bound-and-true-p display-line-numbers-mode)
            (display-line-numbers-mode -1))))
      (lispm-desktop-app-ui--dress-window-presentation window app owned))))

(defun lispm-desktop-app-ui--dress-frame (frame)
  "Reconcile App UI presentation on FRAME when it is an active App UI frame.
Pooled frames and frames without `lispm-desktop-app-ui' are ignored.
This is one of `window-buffer-change-functions'."
  (when (and (frame-live-p frame)
             (not (frame-parameter frame 'lispm-desktop-pooled))
             (frame-parameter frame 'lispm-desktop-app-ui))
    (dolist (window (window-list frame 'never))
      (lispm-desktop-app-ui-dress window))))

(defun lispm-desktop-app-ui--dress-all-frames ()
  "Give the windows of every installed application's open frame its
interface again, as after the desktop look changes."
  (dolist (frame (frame-list))
    (lispm-desktop-app-ui--dress-frame frame)))

(defun lispm-desktop-app-ui--mode-changed ()
  "Give the current buffer its interface again in the applications' windows
showing it, its mode having changed and taken it away.
This is one of `after-change-major-mode-hook'."
  (dolist (window (get-buffer-window-list nil 'never t))
    (when (lispm-desktop-app-ui-app window)
      (lispm-desktop-app-ui-dress window))))

(defun lispm-desktop-app-ui--refresh-pages ()
  "Show the pages of the applications' buffers again, in the language now
spoken.  This is one of `lispm-desktop-language-changed-hook'."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when lispm-desktop-app-ui-mode
        (lispm-desktop-app-ui--refresh-page)))))

;;;; What an application needs
;;
;; An application may use programs, libraries and applications beyond
;; Emacs, as EMMS a player: its catalog declares them as its needs (see
;; lispm-desktop-needs.el), and the App Store passes them on as its
;; :needs.  One missing whose stand-in is installed, as macOS's afplay
;; for mpv, is offered from the Help menu; one missing with nothing
;; standing in is offered as the application opens, once a session.

(defun lispm-desktop-app-ui-needs (app)
  "Return what APP needs beyond Emacs.  APP's :needs may be a function
returning them, as the App Store's are, read from its catalog."
  (let ((needs (lispm-desktop-app-ui--app-property app :needs)))
    (if (functionp needs) (funcall needs) needs)))

(defvar lispm-desktop-app-ui--told nil
  "The applications offered this session what they need and lack.")

(defun lispm-desktop-app-ui--offer-missing (app)
  "Offer once a session to install what APP needs and lacks, with nothing
standing in for it."
  (unless (memq app lispm-desktop-app-ui--told)
    (push app lispm-desktop-app-ui--told)
    (lispm-desktop-app-ui-install-needs app t)))

(defun lispm-desktop-app-ui-install-needs (app &optional missing)
  "Offer to install what APP needs and lacks, those with a stand-in too
unless MISSING; once they are installed, call its skin's :installed."
  (interactive (list (lispm-desktop-app-ui--buffer-app)))
  (let ((installed (plist-get (lispm-desktop-app-ui--app-skin app) :installed))
        (needs (lispm-desktop-needs-missing (lispm-desktop-app-ui-needs app) (not missing))))
    (when needs
      (lispm-desktop-needs-ask needs (lispm-desktop-app-ui-name app)
                               (and installed
                                    (lambda (present)
                                      (when present
                                        (lispm-desktop-app-ui--safely installed))))))))

;;;; Opening an application

(declare-function lispm-comfyui-new "lispm-comfyui" ())
(declare-function lispm-comfyui-graph-nodes "lispm-comfyui" (graph))
(defvar lispm-comfyui--name)
(defvar lispm-comfyui--root)
(defvar lispm-comfyui--modified)

(defun lispm-desktop-app-ui--default-buffer-p (app buffer)
  "Return non-nil when BUFFER is in the default state of application APP."
  (with-current-buffer buffer
    (pcase app
      ('comfyui
       (or (derived-mode-p 'lispm-comfyui-workflows-mode)
           (and (derived-mode-p 'lispm-comfyui-mode)
                (null (bound-and-true-p lispm-comfyui--name))
                (null (and (bound-and-true-p lispm-comfyui--root)
                           (fboundp 'lispm-comfyui-graph-nodes)
                           (lispm-comfyui-graph-nodes lispm-comfyui--root))))))
      ('calculator
       (derived-mode-p 'calc-mode 'lispm-desktop-app-skins-calc-keypad-mode))
      ('mail
       (derived-mode-p 'lispm-mail-mode 'lispm-mail-mailboxes-mode 'lispm-mail-message-mode))
      ('shrdlu
       (derived-mode-p 'lispm-shrdlu-mode 'lispm-shrdlu-world-mode))
      ('lispm
       (derived-mode-p 'lispm-chat-mode))
      (_
       (let ((mode (lispm-desktop-app-ui--app-property app :mode)))
         (or (null mode) (derived-mode-p mode)))))))

(defun lispm-desktop-app-ui-close-window (window)
  "When WINDOW in an application's frame shows a non-default buffer, close
that buffer and return WINDOW to the application's default buffer,
returning non-nil; return nil when WINDOW is already on the default
buffer so the application's frame can close."
  (when-let* ((_ (window-live-p window))
              (app (lispm-desktop-app-ui-app window))
              (window (if (and (eq app 'comfyui)
                               (with-current-buffer (window-buffer window)
                                 (derived-mode-p 'lispm-comfyui-workflows-mode)))
                          (or (seq-find (lambda (w)
                                          (with-current-buffer (window-buffer w)
                                            (derived-mode-p 'lispm-comfyui-mode)))
                                        (window-list (window-frame window) 'never))
                              window)
                        window))
              (buffer (window-buffer window))
              ((not (lispm-desktop-app-ui--default-buffer-p app buffer))))
    (cond
     ((eq app 'comfyui)
      (with-current-buffer buffer
        (when (or (not (bound-and-true-p lispm-comfyui--modified))
                  (lispm-ui-confirm (format "The workflow %s has changes not saved; let them go?"
                                            (or (bound-and-true-p lispm-comfyui--name) "Untitled"))))
          (with-selected-window window
            (let ((old (current-buffer)))
              (dolist (buf (buffer-list))
                (when (and (buffer-live-p buf)
                           (eq (buffer-local-value 'major-mode buf) 'lispm-comfyui-mode)
                           (or (eq buf old)
                               (not (buffer-local-value 'lispm-comfyui--modified buf))))
                  (with-current-buffer buf
                    (setq lispm-comfyui--modified nil))
                  (unless (eq buf old)
                    (kill-buffer buf))))
              (setq lispm-comfyui--modified nil
                    lispm-comfyui--name nil)
              (when (fboundp 'lispm-comfyui-new)
                (lispm-comfyui-new))
              (when (and (buffer-live-p old) (not (eq old (current-buffer))))
                (kill-buffer old))
              (lispm-desktop-app-ui-dress window)))))
      t)
     (t
      (when (lispm-desktop-platinum-confirm-close buffer)
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buffer))
        (when (window-live-p window)
          (let ((skin (lispm-desktop-app-ui--app-skin app))
                (default-buf (seq-find (lambda (buf)
                                         (and (buffer-live-p buf)
                                              (eq (buffer-local-value 'lispm-desktop-app-ui--app buf) app)
                                              (lispm-desktop-app-ui--default-buffer-p app buf)))
                                       (buffer-list)))
                (command (lispm-desktop-app-ui--app-property app :command)))
            (with-selected-window window
              (set-window-dedicated-p window nil)
              (cond ((plist-get skin :restore)
                     (funcall (plist-get skin :restore)))
                    (default-buf
                     (switch-to-buffer default-buf))
                    ((plist-get skin :run)
                     (funcall (plist-get skin :run)))
                    ((commandp command)
                     (call-interactively command)))
              (lispm-desktop-app-ui-own-buffer (current-buffer) app))
            (when (window-live-p window)
              (lispm-desktop-app-ui-dress window)))))
      t))))

(defun lispm-desktop-app-ui-run (app command)
  "Open application APP in its window, selected: on the buffer it showed
when its window was closed, if still there, as a Mac OS 9 application
kept its documents while its windows were closed; else as its :run
says, or by COMMAND, as typed.  A game is so found as it was left,
rather than asked whether to abandon it; an application whose window
held several panes runs its :restore, :run or COMMAND so all of its
panes come back.  What it needs and lacks is offered first."
  (lispm-desktop-needs-refresh (lispm-desktop-app-ui-needs app))
  (unless noninteractive
    (run-at-time 0 nil #'lispm-desktop-app-ui--offer-missing app))
  (when (eq app 'comfyui)
    (dolist (buf (buffer-list))
      (when (and (buffer-live-p buf)
                 (eq (buffer-local-value 'major-mode buf) 'lispm-comfyui-workflows-mode)
                 (not (get-buffer-window buf t)))
        (kill-buffer buf))))
  (let ((buffer (alist-get app lispm-desktop-app-ui--buffers))
        (skin (lispm-desktop-app-ui--app-skin app)))
    (cond ((and (buffer-live-p buffer) (plist-get skin :restore))
           (funcall (plist-get skin :restore)))
          ((and (buffer-live-p buffer) (not (memq app lispm-desktop-app-ui--panes)))
           (switch-to-buffer buffer))
          ((plist-get skin :run)
           (funcall (plist-get skin :run)))
          (t (call-interactively command)))
    (dolist (win (window-list (selected-frame) 'never))
      (let ((buf (window-buffer win)))
        (unless (eq buf (lispm-desktop-app-window-blank))
          (lispm-desktop-app-ui-own-buffer buf app)
          (lispm-desktop-app-ui-dress win))))))

;;;; Auditing the applications

(defun lispm-desktop-app-ui--audit-window (window)
  "Return what WINDOW, an application's window, lacks of its interface, as
a list of strings."
  (with-current-buffer (window-buffer window)
    (let ((frame (window-frame window)))
      (delq nil
            (list (unless lispm-desktop-app-ui-mode "no interface")
                  (when (string-match-p "\\`[ *]" (lispm-desktop-platinum-buffer-title (current-buffer)))
                    "titled by its buffer")
                  (when (bound-and-true-p display-line-numbers-mode) "line numbers")
                  (when (and (lispm-desktop-app-ui-game-p) (null (lispm-desktop-app-ui-buttons)))
                    "no buttons")
                  (when (null (lispm-desktop-app-ui--mode-menus lispm-desktop-app-ui--app window))
                    "no menu")
                  (when (null (lispm-desktop-app-ui-key-list)) "no keys")
                  (pcase-let* ((`(,width . ,height) (window-text-pixel-size window nil nil 4000 4000))
                               ;; A board is centred, which the text's width counts.
                               (width (or (car (lispm-desktop-app-board-size)) width)))
                    (when (and (lispm-desktop-app-ui-fit-p)
                               (or (> width (+ 4 (window-body-width window t)))
                                   (> height (+ 4 (window-body-height window t)))))
                      (format "shows %dx%d in %dx%d" width height
                              (window-body-width window t) (window-body-height window t))))
                  (unless (frame-visible-p frame) "not shown"))))))

(defun lispm-desktop-app-ui-audit (&optional apps)
  "Open each application installed, or of APPS, check what of its interface
it lacks, close it again, and list what was found.  An application found
lacking needs a description, see `lispm-desktop-app-ui-define'."
  (interactive)
  (let ((apps (or apps (mapcar #'car (seq-filter (lambda (app) (lispm-desktop-app-ui--app-property
                                                                  (car app) :store))
                                                 lispm-desktop-apps))))
        (report nil))
    (dolist (app apps)
      (let ((opened (not (lispm-desktop-app-window-open-p app))))
        (condition-case err
            (progn
              (lispm-desktop-apps-activate app)
              ;; Boards are drawn, and windows fitted, by timers.
              (dotimes (_ 3) (redisplay t) (sit-for 0.5))
              (let ((window (lispm-desktop-app-ui-window app)))
                (push (cons app (if window (lispm-desktop-app-ui--audit-window window) '("no window")))
                      report)))
          (error (push (list app (error-message-string err)) report)))
        (when opened
          (lispm-desktop-app-window-close app))))
    (with-current-buffer (get-buffer-create "*Application Audit*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (pcase-dolist (`(,app . ,lacks) (nreverse report))
          (insert (format "%-12s %s\n" app (if lacks (string-join lacks ", ") "ok"))))
        (special-mode))
      (display-buffer (current-buffer)))
    report))

;;;; Scroll bars

(defun lispm-desktop-app-ui--scroll-bar (buffer)
  "Say that BUFFER's window has no scroll bar when it shows a board or a
game's grid, which its window holds whole.
This is one of `lispm-desktop-platinum-scroll-bar-functions'."
  (with-current-buffer buffer
    (when (and lispm-desktop-app-ui-mode
               (or lispm-desktop-app-board (lispm-desktop-app-ui-fit-p)))
      'no)))

;;;; Where an application's buffers show
;;
;; A buffer of an installed application shown from outside its window, as
;; an agent's skill shows SHRDLU's dialogue with `display-buffer', shows
;; in the application's window, opened or brought in front first: the
;; skill knows nothing of the desktop.  Switching to it in place, as
;; `switch-to-buffer' does, keeps it where it is asked for.

(defun lispm-desktop-app-ui--home (buffer)
  "Return the installed application whose window BUFFER belongs in, or nil:
the one whose window gave it its interface, or the :app its mode's skin
names, installed from the App Store."
  (when-let* ((app (or (buffer-local-value 'lispm-desktop-app-ui--app buffer)
                       (car (ensure-list (plist-get (lispm-desktop-app-ui-skin buffer) :app)))))
              ((plist-get (alist-get app lispm-desktop-apps) :store)))
    app))

(defun lispm-desktop-app-ui--elsewhere-p (buffer-or-name action)
  "Return non-nil when an installed application's buffer is about to show
outside its window, ACTION not asking for the selected window.  Not while
the user reads in a minibuffer, but for the LispM bar's field: there
LispM itself shows what it opens, the bar kept in front.
This is the `display-buffer-alist' condition sending it there."
  (when-let* ((buffer (get-buffer buffer-or-name))
              (app (lispm-desktop-app-ui--home buffer)))
    (and (not (eq (lispm-desktop-app-ui-app) app))
         (not (memq 'display-buffer-same-window (ensure-list (car-safe action))))
         (let ((minibuffer (active-minibuffer-window)))
           (or (not minibuffer)
               (and (fboundp 'lispm-desktop-bar-field-p)
                    (lispm-desktop-bar-field-p (window-frame minibuffer))))))))

(defun lispm-desktop-app-ui-display-home (buffer alist)
  "Display BUFFER in its application's window, opened or brought in front
first, per ALIST; return the window, or nil when it could not open.
This is a `display-buffer' action function."
  (let ((app (lispm-desktop-app-ui--home buffer)))
    (lispm-desktop-apps-activate app)
    (when-let* ((frame (lispm-desktop-app-window-of-app app)))
      (window--display-buffer buffer (frame-selected-window frame) 'reuse alist))))

;;;; Set up

(defun lispm-desktop-setup-app-ui ()
  "Give the installed applications' windows the desktop's interface."
  (add-hook 'window-buffer-change-functions #'lispm-desktop-app-ui--dress-frame)
  ;; After the globalized minor modes, as `global-display-line-numbers-mode',
  ;; have turned themselves on in the buffer.
  (add-hook 'after-change-major-mode-hook #'lispm-desktop-app-ui--mode-changed 90)
  (add-hook 'lispm-desktop-app-board-resized-functions #'lispm-desktop-app-ui--fit-board)
  (add-hook 'lispm-desktop-platinum-scroll-bar-functions #'lispm-desktop-app-ui--scroll-bar)
  (add-hook 'lispm-desktop-language-changed-hook #'lispm-desktop-app-ui--refresh-pages)
  (add-hook 'lispm-desktop-look-changed-hook #'lispm-desktop-app-ui--dress-all-frames)
  (add-to-list 'display-buffer-alist '(lispm-desktop-app-ui--elsewhere-p lispm-desktop-app-ui-display-home))
  (advice-add 'y-or-n-p :around #'lispm-desktop-app-ui--asking)
  (advice-add 'yes-or-no-p :around #'lispm-desktop-app-ui--asking))

(provide 'lispm-desktop-app-ui)
;;; lispm-desktop-app-ui.el ends here
