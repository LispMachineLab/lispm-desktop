;;; lispm-desktop-store-search.el --- Search for Store  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-store.el.

;;; Code:

(require 'face-remap)
(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'delsel)
(require 'lispm-desktop-core)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-tty-images)
(require 'lispm-ui-frp)
(require 'lispm-desktop-store-catalog "store/lispm-desktop-store-catalog")
(require 'lispm-desktop-store-details "store/lispm-desktop-store-details")
(require 'lispm-desktop-store-grid "store/lispm-desktop-store-grid")
(require 'lispm-desktop-store-job "store/lispm-desktop-store-job")
(require 'lispm-desktop-store-jobs "store/lispm-desktop-store-jobs")

(declare-function lispm-desktop-store--in-window "store/lispm-desktop-store-commands" (function))
(declare-function lispm-desktop-store-show "store/lispm-desktop-store-commands" ())
(defvar evil-emacs-state-cursor)
(defvar evil-normal-state-cursor)
(defvar lispm-desktop-store-buffer-name)
(defvar lispm-desktop-store--category)
(defvar lispm-desktop-store--filter)
(defvar lispm-desktop-store--selected)
(defvar lispm-desktop-store--grid-page)
(defvar lispm-desktop-store--status-text)
(defvar lispm-desktop-store--width)
(defvar lispm-desktop-store--face-cookie)
(defvar lispm-desktop-store-margin)
(defvar lispm-desktop-store-sidebar-width)
(defvar lispm-desktop-store--jobs)
(defvar lispm-desktop-store-field-map)
(defvar lispm-desktop-store-clear-map)

;;;;; Drawing the window

(defun lispm-desktop-store--placard ()
  "Return what the placard says: the App Store's doing, what it installs
or updates, or its count."
  (or lispm-desktop-store--status-text
      (when-let* ((job (seq-find (lambda (job) (eq (lispm-desktop-store-job-state job) 'running))
                                 lispm-desktop-store--jobs)))
        (let* ((waiting (seq-count (lambda (job) (eq (lispm-desktop-store-job-state job) 'waiting))
                                   lispm-desktop-store--jobs))
               (name (plist-get (cdr (lispm-desktop-store-job-item job)) :name))
               (percent (round (* 100 (lispm-desktop-store-job-fraction job))))
               (doing (if (eq (lispm-desktop-store-job-action job) 'install)
                          (lispm-desktop-tr "Installing “%s”… %d%%" name percent)
                        (lispm-desktop-tr "Updating “%s”… %d%%" name percent))))
          (if (> waiting 0)
              (lispm-desktop-tr-n "%s, %d waiting" "%s, %d waiting" waiting doing waiting)
            doing)))
      (let* ((items (lispm-desktop-store-items))
             (installed (seq-count (lambda (item) (lispm-desktop-store-installed-p (car item))) items)))
        (lispm-desktop-tr-n "%d item, %d installed" "%d items, %d installed" (length items)
                            (length items) installed))))

(defun lispm-desktop-store--keep-selection ()
  "Keep the item selected one the window shows: on the grid, nil when it
is not among the items shown; on an item's page, one listed still, else
the grid shows again."
  (when (and (eq lispm-desktop-store--view 'item)
             (not (assq lispm-desktop-store--selected (lispm-desktop-store-items))))
    (setq lispm-desktop-store--view 'grid))
  (when (eq lispm-desktop-store--view 'grid)
    (let ((shown (lispm-desktop-store--shown)))
      (unless (assq lispm-desktop-store--selected shown)
        (setq lispm-desktop-store--selected nil))
      (setq lispm-desktop-store--grid-page
            (lispm-desktop-store--page-of shown (lispm-desktop-store--page-size))))))

(defun lispm-desktop-store--protect (field)
  "Make the window's text read-only, but the search field's, FIELD, (START
. END), and put the field's overlay over it.  Text typed in the field
takes none of the properties of the text around it."
  (pcase-let ((`(,start . ,end) field))
    (add-text-properties (point-min) start '(read-only t))
    (add-text-properties end (point-max) '(read-only t))
    ;; Nothing goes before the window's first line either.
    (put-text-property (point-min) (1+ (point-min)) 'front-sticky '(read-only))
    (put-text-property (1- start) start 'rear-nonsticky t)
    (unless lispm-desktop-store--field
      (setq lispm-desktop-store--field (make-overlay start end nil nil t))
      (overlay-put lispm-desktop-store--field 'field 'lispm-desktop-store-search)
      (overlay-put lispm-desktop-store--field 'keymap lispm-desktop-store-field-map)
      (overlay-put lispm-desktop-store--field 'pointer 'text))
    (move-overlay lispm-desktop-store--field start end)))

(defun lispm-desktop-store--render ()
  "Draw the App Store's window again, what has the keyboard kept: a push
button, or the search field, where in it point and the mark were.  On
the page drawn before, point stays too; a page shown anew shows its
first page.  The window shows its buffer from its start: it never
scrolls.  While an input method composes in the field, it is drawn once
the composing ends."
  (run-hooks 'lispm-desktop-store-changed-hook)
  (when-let* ((buffer (get-buffer lispm-desktop-store-buffer-name)))
    (with-current-buffer buffer
      (if (lispm-desktop-store--composing-p)
          (run-with-timer lispm-desktop-store-search-delay nil #'lispm-desktop-store--render)
        (let* ((inhibit-read-only t)
               (inhibit-modification-hooks t)
               (window (get-buffer-window buffer t))
               (width (if window (window-body-width window t) 640))
               (height (if window (window-body-height window t) 600))
               (here (if window (window-point window) (point)))
               (button (get-text-property here 'lispm-ui-label))
               (bounds (lispm-desktop-store--field-bounds))
               (in-field (and bounds (<= (car bounds) here (cdr bounds))
                              (list (- here (car bounds))
                                    (and (mark t) (<= (car bounds) (mark t) (cdr bounds))
                                         (- (mark t) (car bounds))))))
               field same)
          (setq lispm-desktop-store--width width
                lispm-desktop-store--height height)
          (unless (assq lispm-desktop-store--category (lispm-desktop-store--categories))
            (setq lispm-desktop-store--category 'all))
          (lispm-desktop-store--keep-selection)
          (lispm-ui-frp-batch
            (lispm-ui-signal-set lispm-desktop-store-catalogs-signal lispm-desktop-store--catalogs)
            (lispm-ui-signal-set lispm-desktop-store-view-signal
                                 (list :view lispm-desktop-store--view
                                       :category lispm-desktop-store--category
                                       :filter lispm-desktop-store--filter
                                       :selected lispm-desktop-store--selected
                                       :page lispm-desktop-store--grid-page)))
          (setq same (equal (lispm-desktop-store--page) lispm-desktop-store--drawn))
          (unless same
            (setq lispm-desktop-store--page-number 0))
          (when lispm-desktop-store--face-cookie
            (face-remap-remove-relative lispm-desktop-store--face-cookie))
          (setq lispm-desktop-store--face-cookie
                (face-remap-add-relative 'default `(:background ,(lispm-ui-color :chrome))))
          (when lispm-desktop-store--field
            (delete-overlay lispm-desktop-store--field))
          (erase-buffer)
          (setq field (lispm-desktop-store--insert-top width))
          (if (eq lispm-desktop-store--view 'item)
              (lispm-desktop-store--insert-page width height)
            (lispm-desktop-store--insert-grid width height))
          (lispm-desktop-store--insert-buttons)
          (lispm-desktop-store--protect field)
          (goto-char (point-min))
          (cond
           (in-field
            (pcase-let ((`(,point ,mark) in-field)
                        (`(,from . ,to) field))
              (goto-char (min to (+ from point)))
              (when mark
                (set-marker (mark-marker) (min to (+ from mark))))))
           ((and button same)
            (let ((position (point-min)))
              (while (and (setq position (next-single-property-change position 'lispm-ui-label))
                          (not (equal (get-text-property position 'lispm-ui-label) button))))
              (goto-char (or position (point-min)))))
           (same
            (goto-char (min here (point-max)))))
          (when window
            (set-window-start window (point-min) t)
            (set-window-point window (point)))
          (setq lispm-desktop-store--drawn (lispm-desktop-store--page))
          (lispm-desktop-store--dress-field)
          ;; Icons as images where the terminal shows them.
          (when (and window (lispm-desktop-tty-p))
            (lispm-desktop-tty-images-show-marked window))
          (setq lispm-ui-focus nil)
          (lispm-ui-show-focus)
          (force-mode-line-update)
          (when (and window (eq lispm-desktop-store--view 'grid))
            (lispm-desktop-store--measure window height)))))))

(defun lispm-desktop-store--measure (window height)
  "Measure the rows over and under the grid as WINDOW, HEIGHT pixels tall,
shows them, and draw the window again when the page should hold more
lines or fewer, so that its push buttons show whole."
  (let* ((categories (length (lispm-desktop-store--categories)))
         (lines (lispm-desktop-store--page-lines height categories lispm-desktop-store--rows-height))
         (rows (- (cdr (window-text-pixel-size window nil nil nil nil))
                  (* lines (lispm-desktop-store--tile-height)))))
    (unless (eql rows lispm-desktop-store--rows-height)
      (setq lispm-desktop-store--rows-height rows)
      (unless (= lines (lispm-desktop-store--page-lines height categories rows))
        (lispm-desktop-store--render)))))

(defun lispm-desktop-store--refit (window)
  "Draw the window again once WINDOW's size changed: the grid's pages hold
what fits.  This is a buffer-local `window-size-change-functions' function."
  (unless (and (eql (window-body-width window t) lispm-desktop-store--width)
               (eql (window-body-height window t) lispm-desktop-store--height))
    (lispm-desktop-store--render)))

;;;;; The search field

(defun lispm-desktop-store--field-bounds ()
  "Return where the search field's text is, (START . END), or nil."
  (when-let* ((field lispm-desktop-store--field)
              ((overlay-buffer field)))
    (cons (overlay-start field) (overlay-end field))))

(defun lispm-desktop-store--in-field-p (&optional position)
  "Return non-nil when POSITION, by default point, is in the search field."
  (when-let* ((bounds (lispm-desktop-store--field-bounds)))
    (<= (car bounds) (or position (point)) (cdr bounds))))

(defun lispm-desktop-store--field-focused-p ()
  "Return non-nil while the search field has the keyboard: point in it, in
the window selected."
  (and (eq (window-buffer) (current-buffer))
       (lispm-desktop-store--in-field-p (window-point))))

(defun lispm-desktop-store--dress-field ()
  "Draw the search field as Mac OS 9's edit text field, as wide as the list
of categories under it: framed, ringed while it has the keyboard, and
the cursor in it then; empty, it reads Search, dimmed, else a × at its
end empties it."
  (when-let* ((field lispm-desktop-store--field)
              ((overlay-buffer field)))
    (let* ((focused (lispm-desktop-store--field-focused-p))
           (face (if focused 'lispm-ui-field-focused 'lispm-ui-field))
           (empty (= (overlay-start field) (overlay-end field)))
           (end (if (lispm-desktop-tty-p)
                    (1- lispm-desktop-store-text-categories-width)
                  (+ lispm-desktop-store-margin lispm-desktop-store-sidebar-width)))
           (pad (propertize " " 'face face 'display `(space :width (,(lispm-desktop-px 4)))))
           (cursor (and focused '(bar . 1))))
      (setq lispm-desktop-store--field-focused focused)
      (overlay-put field 'face face)
      (overlay-put field 'help-echo (lispm-desktop-tr "Search the App Store"))
      ;; Each string over the field starts a frame of its own: while it
      ;; is empty, one string draws it all.
      (overlay-put field 'before-string (unless empty pad))
      ;; The cursor at the text's end stands on what follows it.
      (overlay-put field 'after-string
                   (concat (if empty
                               (concat pad
                                       (propertize (lispm-desktop-tr "Search") 'cursor t
                                                   'face `(:inherit ,face :foreground
                                                                    ,(lispm-ui-grey
                                                                      lispm-ui-current-palette #x88))))
                             (propertize " " 'face face 'cursor t))
                           (propertize " " 'face face 'display
                                       `(space :align-to (,(- end (lispm-desktop-px (if empty 4 18))))))
                           (if empty
                               ""
                             (propertize "×" 'face face 'keymap lispm-desktop-store-clear-map
                                         'pointer 'hand 'help-echo (lispm-desktop-tr "Clear the search")))
                           (propertize " " 'face face 'display `(space :align-to (,end)))))
      (setq-local cursor-type cursor
                  evil-emacs-state-cursor (list cursor)
                  evil-normal-state-cursor (list cursor)))))

(defun lispm-desktop-store--follow-focus (&rest _)
  "Draw the search field again when it took or lost the keyboard, from the
buffer's `post-command-hook' and `window-selection-change-functions'."
  (when-let* ((buffer (get-buffer lispm-desktop-store-buffer-name)))
    (with-current-buffer buffer
      (unless (eq (lispm-desktop-store--field-focused-p) lispm-desktop-store--field-focused)
        (lispm-desktop-store--dress-field)))))

(defun lispm-desktop-store--composing-p ()
  "Return non-nil while an input method composes text in the current
buffer, the text it shows there not yet typed."
  (seq-some (lambda (symbol)
              (and (boundp symbol)
                   (let ((overlay (symbol-value symbol)))
                     (and (overlayp overlay) (eq (overlay-buffer overlay) (current-buffer))
                          (< (overlay-start overlay) (overlay-end overlay))))))
            '(ns-working-overlay quail-overlay)))

(defun lispm-desktop-store--field-changed (start end _length)
  "Take the search field's text as what is searched once it changed; the
grid shows what it matches as typing pauses.  This is a buffer-local
`after-change-functions' function."
  (when-let* ((bounds (lispm-desktop-store--field-bounds))
              ((<= (car bounds) start end (cdr bounds))))
    (let ((text (buffer-substring-no-properties (car bounds) (cdr bounds))))
      (setq lispm-desktop-store--filter (unless (string-empty-p text) text)))
    (lispm-desktop-store--dress-field)
    (lispm-desktop-store--search-soon)))

(defun lispm-desktop-store--search-soon ()
  "Show what the search matches once typing pauses, from the first page."
  (when (timerp lispm-desktop-store--search-timer)
    (cancel-timer lispm-desktop-store--search-timer))
  (let ((buffer (current-buffer)))
    (setq lispm-desktop-store--search-timer
          (run-with-timer lispm-desktop-store-search-delay nil
                          (lambda ()
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (if (lispm-desktop-store--composing-p)
                                    (lispm-desktop-store--search-soon)
                                  (lispm-desktop-store--searched)))))))))

(defun lispm-desktop-store--searched ()
  "Show the grid of what the search matches, or the category's again
after the search was emptied."
  (when (timerp lispm-desktop-store--search-timer)
    (cancel-timer lispm-desktop-store--search-timer))
  (setq lispm-desktop-store--search-timer nil
        lispm-desktop-store--view 'grid
        lispm-desktop-store--selected nil
        lispm-desktop-store--grid-page 0)
  (lispm-desktop-store--render))

(defun lispm-desktop-store--leave-field ()
  "Take the keyboard from the search field for the grid or the item's page."
  (when (lispm-desktop-store--in-field-p)
    (goto-char (point-min))
    (deactivate-mark))
  (when-let* ((window (get-buffer-window (current-buffer) t))
              ((lispm-desktop-store--in-field-p (window-point window))))
    (set-window-point window (point-min))))

(defun lispm-desktop-store--replace-marked ()
  "Delete the text marked in the search field before a command that types
or pastes there, as `delete-selection-mode' does, from the buffer's
`pre-command-hook': the desktop leaves that mode off, and the field
behaves so all the same, its text marked as it takes the keyboard."
  (when (and (not delete-selection-mode) (use-region-p)
             (lispm-desktop-store--in-field-p (region-beginning))
             (lispm-desktop-store--in-field-p (region-end)))
    (let ((delete-selection-mode t))
      (delete-selection-pre-hook))))

(defun lispm-desktop-store-search (&optional text)
  "Search the App Store: the search field takes the keyboard, its text
marked, so that what is typed replaces it, and the grid shows what
matches as typing pauses.  From Lisp, search for TEXT at once; an empty
TEXT shows the category again."
  (interactive)
  (if text
      (lispm-desktop-store--in-window
       (lambda ()
         (setq lispm-desktop-store--filter (unless (string-blank-p text) (string-trim text)))
         (lispm-desktop-store--searched)))
    (let ((buffer (lispm-desktop-store--buffer)))
      (unless (get-buffer-window buffer t)
        (lispm-desktop-store-show))
      (let ((window (get-buffer-window buffer t)))
        (unless (eq (selected-window) window)
          (lispm-desktop-app-window-present 'store)
          (select-window window))
        (with-current-buffer buffer
          (pcase-let ((`(,start . ,end) (lispm-desktop-store--field-bounds)))
            (goto-char end)
            (set-window-point window end)
            (when (< start end)
              (push-mark start t t))
            (lispm-desktop-store--dress-field)))))))

(defun lispm-desktop-store-search-done ()
  "Leave the search field for the grid, which shows what the search
matches at once."
  (interactive)
  (when (timerp lispm-desktop-store--search-timer)
    (lispm-desktop-store--searched))
  (lispm-desktop-store--leave-field)
  (lispm-desktop-store--dress-field))

(defun lispm-desktop-store-clear-search ()
  "Empty the search field: the category searched from shows again."
  (interactive)
  (lispm-desktop-store--in-window
   (lambda ()
     (setq lispm-desktop-store--filter nil)
     (lispm-desktop-store--searched))))

(defun lispm-desktop-store-search-cancel ()
  "Empty the search field, the category showing again; empty already,
leave it for the grid."
  (interactive)
  (if lispm-desktop-store--filter
      (lispm-desktop-store-clear-search)
    (lispm-desktop-store--leave-field)
    (lispm-desktop-store--dress-field)))

(defun lispm-desktop-store-field-forward ()
  "Move point a character on in the search field, never past its end."
  (interactive)
  (when (< (point) (cdr (lispm-desktop-store--field-bounds)))
    (forward-char 1)))

(defun lispm-desktop-store-field-backward ()
  "Move point a character back in the search field, never before its start."
  (interactive)
  (when (> (point) (car (lispm-desktop-store--field-bounds)))
    (backward-char 1)))

(defun lispm-desktop-store-field-beginning ()
  "Move point to the start of the search query inside the field."
  (interactive)
  (when-let* ((bounds (lispm-desktop-store--field-bounds)))
    (goto-char (car bounds))))

(defun lispm-desktop-store-field-end ()
  "Move point to the end of the search query inside the field."
  (interactive)
  (when-let* ((bounds (lispm-desktop-store--field-bounds)))
    (goto-char (cdr bounds))))

(defun lispm-desktop-store-field-backward-delete ()
  "Delete the active selection or previous character inside the search field."
  (interactive)
  (when-let* ((bounds (lispm-desktop-store--field-bounds)))
    (cond ((and (use-region-p)
                (<= (car bounds) (region-beginning))
                (<= (region-end) (cdr bounds)))
           (delete-region (region-beginning) (region-end)))
          ((> (point) (car bounds))
           (delete-region (max (car bounds) (1- (point))) (point))))))

(defun lispm-desktop-store-field-delete ()
  "Delete the active selection or next character inside the search field."
  (interactive)
  (when-let* ((bounds (lispm-desktop-store--field-bounds)))
    (cond ((and (use-region-p)
                (<= (car bounds) (region-beginning))
                (<= (region-end) (cdr bounds)))
           (delete-region (region-beginning) (region-end)))
          ((< (point) (cdr bounds))
           (delete-region (point) (min (cdr bounds) (1+ (point))))))))

(defun lispm-desktop-store-field-kill ()
  "Kill from point to the end of the search query inside the field."
  (interactive)
  (when-let* ((bounds (lispm-desktop-store--field-bounds)))
    (let ((from (max (car bounds) (min (cdr bounds) (point)))))
      (when (< from (cdr bounds))
        (kill-region from (cdr bounds))))))

(defun lispm-desktop-store-field-backward-kill-word ()
  "Kill the previous word inside the search field without crossing its start."
  (interactive)
  (when-let* ((bounds (lispm-desktop-store--field-bounds)))
    (let* ((here (max (car bounds) (min (cdr bounds) (point))))
           (target (save-excursion
                     (goto-char here)
                     (backward-word 1)
                     (max (car bounds) (point)))))
      (when (< target here)
        (kill-region target here)))))

(defun lispm-desktop-store-field-select-all ()
  "Select all text inside the search field."
  (interactive)
  (when-let* ((bounds (lispm-desktop-store--field-bounds)))
    (goto-char (cdr bounds))
    (when (< (car bounds) (cdr bounds))
      (push-mark (car bounds) t t))))

(defvar lispm-desktop-store-field-map
  (let ((map (define-keymap :full t
               "RET" #'lispm-desktop-store-search-done
               "C-n" #'lispm-desktop-store-search-done
               "<down>" #'lispm-desktop-store-search-done
               "C-g" #'lispm-desktop-store-search-cancel
               "DEL" #'lispm-desktop-store-field-backward-delete
               "<backspace>" #'lispm-desktop-store-field-backward-delete
               "C-d" #'lispm-desktop-store-field-delete
               "<deletechar>" #'lispm-desktop-store-field-delete
               "C-a" #'lispm-desktop-store-field-beginning
               "<home>" #'lispm-desktop-store-field-beginning
               "C-e" #'lispm-desktop-store-field-end
               "<end>" #'lispm-desktop-store-field-end
               "C-k" #'lispm-desktop-store-field-kill
               "M-DEL" #'lispm-desktop-store-field-backward-kill-word
               "M-<backspace>" #'lispm-desktop-store-field-backward-kill-word
               "C-<backspace>" #'lispm-desktop-store-field-backward-kill-word
               "C-w" #'lispm-desktop-store-field-backward-kill-word
               "M-a" #'lispm-desktop-store-field-select-all
               "s-a" #'lispm-desktop-store-field-select-all
               "C-f" #'lispm-desktop-store-field-forward
               "C-b" #'lispm-desktop-store-field-backward
               "<right>" #'lispm-desktop-store-field-forward
               "<left>" #'lispm-desktop-store-field-backward)))
    ;; What is typed goes in the field, the window's letter keys aside.
    (set-char-table-range (nth 1 map) '(32 . 126) #'self-insert-command)
    (lispm-desktop-bind-clipboard-keys map)
    map)
  "Keymap of the App Store's search field: what is typed goes in it, and
Emacs's keys edit it, the window's own letter keys left aside.  Return,
C-n and Tab leave it for the grid; C-g empties it, then leaves it.")

(defvar-keymap lispm-desktop-store-clear-map
  :doc "Keymap of the × at the end of the search field, which empties it."
  "<down-mouse-1>" #'ignore
  "<mouse-1>" #'lispm-desktop-store-clear-search)

(provide 'lispm-desktop-store-search)
;;; lispm-desktop-store-search.el ends here
