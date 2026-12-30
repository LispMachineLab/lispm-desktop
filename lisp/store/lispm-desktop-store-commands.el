;;; lispm-desktop-store-commands.el --- Commands for Store  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-store.el.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-ui-modal)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-needs)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-catalog)
(require 'lispm-desktop-markdown)
(require 'lispm-desktop-tty-images)
(require 'lispm-desktop-store-catalog "store/lispm-desktop-store-catalog")
(require 'lispm-desktop-store-details "store/lispm-desktop-store-details")
(require 'lispm-desktop-store-grid "store/lispm-desktop-store-grid")
(require 'lispm-desktop-store-job "store/lispm-desktop-store-job")
(require 'lispm-desktop-store-jobs "store/lispm-desktop-store-jobs")
(require 'lispm-desktop-store-maintenance "store/lispm-desktop-store-maintenance")
(require 'lispm-desktop-store-packages "store/lispm-desktop-store-packages")
(require 'lispm-desktop-store-search "store/lispm-desktop-store-search")

(defvar lispm-desktop-context-menu-function)
(defvar lispm-desktop-store-categories)
(defvar lispm-desktop-store--category)
(defvar lispm-desktop-store--filter)
(defvar lispm-desktop-store--selected)
(defvar lispm-desktop-store--grid-page)
(defvar lispm-desktop-store--pressed)
(defvar lispm-desktop-store--width)
(defvar lispm-desktop-store-grid-map)
(declare-function lispm-ui-menu "lispm-ui-menu" (items &optional x y align))
(declare-function lispm-desktop-popup-frame-xy "lispm-desktop-popup" (position))
(declare-function lispm-desktop-alias-possible-p "lispm-desktop-surface" (app))
(declare-function lispm-desktop-make-alias "lispm-desktop-surface" (app))
(declare-function lispm-desktop-characters-app-menu-items "lispm-desktop-characters" (app))
(defvar lispm-desktop-store-page-map)

;;;;; Commands of the window

(defun lispm-desktop-store--in-window (function)
  "Call FUNCTION in the App Store's buffer, as from its menus."
  (with-current-buffer (lispm-desktop-store--buffer)
    (funcall function)))

(defun lispm-desktop-store--select (id)
  "Select the item ID and draw the window again: the grid turns to the page
holding it; an item's page shows its page."
  (lispm-desktop-store--in-window
   (lambda ()
     (unless (eq id lispm-desktop-store--selected)
       (setq lispm-desktop-store--selected id)
       (lispm-desktop-store--render)))))

(defun lispm-desktop-store--columns ()
  "Return how many items a line of the grid holds, as last drawn."
  (nth 1 (lispm-desktop-store--grid (or lispm-desktop-store--width 640))))

(defun lispm-desktop-store--move (step)
  "Select the item STEP places from the one selected in the grid, the
first of the page shown when none is selected, or the first or the last
past either end."
  (lispm-desktop-store--in-window
   (lambda ()
     (when-let* ((ids (mapcar #'car (lispm-desktop-store--shown))))
       (let ((index (seq-position ids lispm-desktop-store--selected)))
         (lispm-desktop-store--select
          (if index
              (nth (max 0 (min (1- (length ids)) (+ index step))) ids)
            (or (caar (lispm-desktop-store--page-items)) (car ids)))))))))

(defun lispm-desktop-store--item-page-p ()
  "Return non-nil while the App Store's window shows an item's page."
  (eq (buffer-local-value 'lispm-desktop-store--view (lispm-desktop-store--buffer)) 'item))

(defun lispm-desktop-store--turn-item-page (step)
  "Show the page STEP pages on of the item's page shown, STEP negative
back; past either end, nothing."
  (lispm-desktop-store--in-window
   (lambda ()
     (let ((number (+ lispm-desktop-store--page-number step)))
       (when (< -1 number lispm-desktop-store--page-count)
         (setq lispm-desktop-store--page-number number)
         (lispm-desktop-store--render))))))

(defun lispm-desktop-store-forward ()
  "Select the next item of the grid; on an item's page, show the next's."
  (interactive)
  (lispm-desktop-store--move 1))

(defun lispm-desktop-store-backward ()
  "Select the previous item of the grid; on an item's page, show the
previous one's."
  (interactive)
  (lispm-desktop-store--move -1))

(defun lispm-desktop-store-down ()
  "Select the item under the one selected in the grid; on an item's page,
show its next page, as the window never scrolls."
  (interactive)
  (if (lispm-desktop-store--item-page-p)
      (lispm-desktop-store--turn-item-page 1)
    (lispm-desktop-store--move (lispm-desktop-store--in-window #'lispm-desktop-store--columns))))

(defun lispm-desktop-store-up ()
  "Select the item over the one selected in the grid; on an item's page,
show its previous page."
  (interactive)
  (if (lispm-desktop-store--item-page-p)
      (lispm-desktop-store--turn-item-page -1)
    (lispm-desktop-store--move (- (lispm-desktop-store--in-window #'lispm-desktop-store--columns)))))

(defun lispm-desktop-store-next-page (&optional back)
  "Show the grid's next page, or the previous page when BACK; on an
item's page, its next page or its previous one."
  (interactive)
  (if (lispm-desktop-store--item-page-p)
      (lispm-desktop-store--turn-item-page (if back -1 1))
    (lispm-desktop-store--in-window
     (lambda ()
       (let* ((items (lispm-desktop-store--shown))
              (size (lispm-desktop-store--page-size))
              (page (+ (lispm-desktop-store--page-of items size) (if back -1 1))))
         (when (< -1 page (lispm-desktop-store--pages (length items) size))
           (setq lispm-desktop-store--grid-page page)
           (when lispm-desktop-store--selected
             (setq lispm-desktop-store--selected (car (nth (* page size) items))))
           (lispm-desktop-store--render)))))))

(defun lispm-desktop-store-previous-page ()
  "Show the grid's previous page; on an item's page, its previous page."
  (interactive)
  (lispm-desktop-store-next-page t))

(defun lispm-desktop-store-show-category (category)
  "Show the items of CATEGORY, a key of `lispm-desktop-store-categories',
in the grid; the search field empties."
  (interactive (list (lispm-desktop-store--in-window
                      (lambda ()
                        (let ((choices (mapcar (pcase-lambda (`(,category ,name . ,_)) (cons category name))
                                               (lispm-desktop-store--categories))))
                          (if-let* ((chosen (lispm-ui-choose
                                             choices lispm-desktop-store--category nil
                                             (string-trim-right (lispm-desktop-tr "Category: ") "[ \t]*:?[ \t]*"))))
                              (car chosen)
                            (signal 'quit nil)))))))
  (lispm-desktop-store--in-window
   (lambda ()
     (setq lispm-desktop-store--category category
           lispm-desktop-store--filter nil
           lispm-desktop-store--view 'grid
           lispm-desktop-store--selected nil
           lispm-desktop-store--grid-page 0)
     (lispm-desktop-store--render))))

(defun lispm-desktop-store-next-category (&optional back)
  "Show the next category's items, or the previous one's when BACK."
  (interactive)
  (lispm-desktop-store--in-window
   (lambda ()
     (let* ((categories (mapcar #'car (lispm-desktop-store--categories)))
            (index (or (seq-position categories lispm-desktop-store--category) 0)))
       (lispm-desktop-store-show-category
        (nth (mod (+ index (if back -1 1)) (length categories)) categories))))))

(defun lispm-desktop-store-previous-category ()
  "Show the previous category's items."
  (interactive)
  (lispm-desktop-store-next-category t))

(defun lispm-desktop-store-show-item (&optional id)
  "Show the page of the item ID, by default the one selected, in place of
the grid: its icon, name and description, its information, and its push
buttons under them.  Go Back, \\`DEL' or \\`M-[', goes back to the grid."
  (interactive)
  (lispm-desktop-store--in-window
   (lambda ()
     (setq lispm-desktop-store--selected
           (or id lispm-desktop-store--selected (user-error (lispm-desktop-tr "Select an item first")))
           lispm-desktop-store--view 'item)
     (lispm-desktop-store--leave-field)
     (lispm-desktop-store--render))))

(defun lispm-desktop-store-back ()
  "Go back from an item's page to the grid, on the page holding the item;
from the grid of a search, back to the category searched from."
  (interactive)
  (lispm-desktop-store--in-window
   (lambda ()
     (cond ((eq lispm-desktop-store--view 'item)
            (setq lispm-desktop-store--view 'grid)
            (lispm-desktop-store--render))
           ((lispm-desktop-store--searching-p)
            (lispm-desktop-store-clear-search))))))

(defun lispm-desktop-store-toggle-item ()
  "Show the selected item's page, as Get Info showed an item's
information; on its page, go back to the grid."
  (interactive)
  (if (lispm-desktop-store--item-page-p)
      (lispm-desktop-store-back)
    (lispm-desktop-store-show-item)))

(define-obsolete-function-alias 'lispm-desktop-store-toggle-information
  #'lispm-desktop-store-toggle-item "0.9.0")

(defun lispm-desktop-store-enter ()
  "Show the selected item's page; on it, press the item's button, as Return
pressed the default button."
  (interactive)
  (if (lispm-desktop-store--item-page-p)
      (lispm-desktop-store-act-selected)
    (lispm-desktop-store-show-item)))

(defun lispm-desktop-store--explain-unavailable (id props)
  "Show in an alert why the item ID, of PROPS, cannot act now."
  (cond
   ((when-let* ((emacs (lispm-desktop-store--newer-emacs props)))
      (lispm-ui-alert 'caution
                      (lispm-desktop-tr "%s runs in Emacs %d or later; this is Emacs %s"
                                        (plist-get props :name) emacs emacs-version)
                      `((,(lispm-desktop-tr "OK") ok default)))
      t))
   ((when-let* ((program (lispm-desktop-store--missing-program props)))
      (let ((install (plist-get props :install)))
        (when (eq 'copy (lispm-ui-alert
                         'caution
                         (lispm-desktop-tr "%s needs `%s', which is not on PATH"
                                           (plist-get props :name) program)
                         (if install
                             `((,(lispm-desktop-tr "Copy Command") copy)
                               (,(lispm-desktop-tr "OK") ok default))
                           `((,(lispm-desktop-tr "OK") ok default)))
                         (when install
                           (lispm-desktop-tr "Install with: %s" install))))
          (kill-new install)
          (message (lispm-desktop-tr "Copied: %s") install)))
      t))
   ((lispm-desktop-store--busy-p id)
    (lispm-ui-alert 'note
                    (lispm-desktop-tr "%s can no longer be stopped" (plist-get props :name))
                    `((,(lispm-desktop-tr "OK") ok default))))
   (t
    (lispm-ui-alert 'note
                    (lispm-desktop-tr "%s is installed" (plist-get props :name))
                    `((,(lispm-desktop-tr "OK") ok default))))))

(defun lispm-desktop-store-act (id)
  "Press the button of the item ID: get it, open it, update it, or stop
installing or updating it."
  (interactive (list (lispm-desktop-store--read-item (lispm-desktop-tr "Item: "))))
  (let* ((props (cdr (assq id (lispm-desktop-store-items)))))
    (pcase (cdr (lispm-desktop-store--action id props))
      ('install (lispm-desktop-store-install id))
      ('open (lispm-desktop-store-open id))
      ('update (lispm-desktop-store-update id))
      ('stop (lispm-desktop-store-stop id))
      (_ (if (and (fboundp 'lispm-ui-gui-action-p) (lispm-ui-gui-action-p))
             (lispm-desktop-store--explain-unavailable id props)
           (lispm-desktop-store--check-program props)
           (when (lispm-desktop-store--busy-p id)
             (user-error (lispm-desktop-tr "%s can no longer be stopped") (plist-get props :name)))
           (user-error (lispm-desktop-tr "%s is installed") (plist-get props :name)))))))

(defun lispm-desktop-store-act-selected ()
  "Press the button of the item selected: Get, Open or Update."
  (interactive)
  (if-let* ((id (lispm-desktop-store--selected-id)))
      (lispm-desktop-store-act id)
    (user-error (lispm-desktop-tr "Select an item first"))))

(defun lispm-desktop-store-update-selected ()
  "Update the item selected."
  (interactive)
  (if-let* ((id (lispm-desktop-store--selected-id)))
      (lispm-desktop-store-update id)
    (user-error (lispm-desktop-tr "Select an item first"))))

(defun lispm-desktop-store-uninstall-selected ()
  "Uninstall the item selected."
  (interactive)
  (if-let* ((id (lispm-desktop-store--selected-id)))
      (lispm-desktop-store-uninstall id)
    (user-error (lispm-desktop-tr "Select an item first"))))

(define-obsolete-function-alias 'lispm-desktop-store-remove-selected
  #'lispm-desktop-store-uninstall-selected "0.9.0")

(defun lispm-desktop-store-make-alias-selected ()
  "Make an alias of the application selected on the desktop, see
`lispm-desktop-make-alias'."
  (interactive)
  (let ((id (or (lispm-desktop-store--selected-id) (user-error (lispm-desktop-tr "Select an item first")))))
    (unless (lispm-desktop-store-installed-p id)
      (user-error (lispm-desktop-tr "“%s” cannot have an alias on the desktop")
                  (plist-get (cdr (assq id (lispm-desktop-store-items))) :name)))
    (lispm-desktop-make-alias id)))

(defun lispm-desktop-store-stop-selected ()
  "Stop installing or updating the item selected, as Command-period
stopped what Mac OS 9 was doing."
  (interactive)
  (if-let* ((id (lispm-desktop-store--selected-id)))
      (lispm-desktop-store-stop id)
    (user-error (lispm-desktop-tr "Select an item first"))))

(defun lispm-desktop-store-show-log-selected ()
  "Show the log of the item selected, which failed to install or update."
  (interactive)
  (if-let* ((id (lispm-desktop-store--selected-id)))
      (lispm-desktop-store-show-log id)
    (user-error (lispm-desktop-tr "Select an item first"))))

(defun lispm-desktop-store--install-commands (props)
  "Return the command installing what the item of PROPS uses and lacks,
or nil: an extension's program, or the item's needs, theirs joined."
  (let ((commands (if (lispm-desktop-store--missing-program props)
                      (ensure-list (plist-get props :install))
                    (delq nil (mapcar #'lispm-desktop-needs-install-command
                                      (lispm-desktop-needs-missing (plist-get props :needs) t))))))
    (and commands (string-join commands " && "))))

(defun lispm-desktop-store--open-url (url)
  "Open URL, a link of an item's introduction, as `browse-url' opens it:
a page or an address only, see `lispm-desktop-catalog-link-schemes'."
  (if (and (string-match "\\`\\([a-zA-Z][a-zA-Z0-9+.-]*\\):" url)
           (member (downcase (match-string 1 url)) lispm-desktop-catalog-link-schemes))
      (browse-url url)
    (user-error (lispm-desktop-tr "The App Store opens no link to %s" url))))

(defun lispm-desktop-store--page-links ()
  "Return the links of the introduction of the item whose page shows, as
\(WORDS . URL)s, or nil."
  (lispm-desktop-store--in-window
   (lambda ()
     (and (eq lispm-desktop-store--view 'item) lispm-desktop-store--selected
          (lispm-desktop-markdown-links
           (lispm-desktop-store--about (cdr (assq lispm-desktop-store--selected (lispm-desktop-store-items)))))))))

(defun lispm-desktop-store-open-link ()
  "Open a link of the introduction of the item whose page shows: its only
one, or the one chosen of them."
  (interactive)
  (let ((links (or (lispm-desktop-store--page-links)
                   (user-error (lispm-desktop-tr "This page has no links")))))
    (lispm-desktop-store--open-url
     (if (cdr links)
         (let ((choices (mapcar (pcase-lambda (`(,words . ,url)) (cons url (format "%s  %s" words url))) links)))
           (if-let* ((chosen (lispm-ui-choose
                              choices nil nil
                              (string-trim-right (lispm-desktop-tr "Open link: ") "[ \t]*:?[ \t]*"))))
               (car chosen)
             (signal 'quit nil)))
       (cdar links)))))

(defun lispm-desktop-store-install-missing ()
  "Install what the item selected needs and lacks, once confirmed."
  (interactive)
  (let* ((id (or (lispm-desktop-store--selected-id) (user-error (lispm-desktop-tr "Select an item first"))))
         (props (cdr (assq id (lispm-desktop-store-items))))
         (needs (or (lispm-desktop-store--needs-to-install props)
                    (user-error (lispm-desktop-tr "Nothing %s needs is missing") (plist-get props :name)))))
    (lispm-desktop-needs-ask needs (plist-get props :name) (lambda (_) (lispm-desktop-store--render)))))

(defun lispm-desktop-store-copy-install-command ()
  "Copy the command installing what the item selected uses and PATH lacks."
  (interactive)
  (let* ((id (lispm-desktop-store--selected-id))
         (install (and id (lispm-desktop-store--install-commands (cdr (assq id (lispm-desktop-store-items)))))))
    (unless install
      (user-error (lispm-desktop-tr "Nothing this item uses is missing")))
    (kill-new install)
    (message (lispm-desktop-tr "Copied: %s") install)))

;;;;; The mouse

(defun lispm-desktop-store--grid-event (event)
  "Return what the mouse EVENT on the grid is on, see `lispm-desktop-store--hit'."
  (let* ((position (event-start event))
         (buffer (window-buffer (posn-window position)))
         (xy (posn-object-x-y position))
         (line (and (posn-point position)
                    (get-text-property (posn-point position) 'lispm-desktop-store-line buffer))))
    (cond
     ;; Drawn in text, what stands there says what it is.
     ((lispm-desktop-tty-p (window-frame (posn-window position)))
      (and line (get-text-property (posn-point position) 'lispm-desktop-store-hit buffer)))
     ((and line xy)
      (with-current-buffer buffer
        (lispm-desktop-store--hit lispm-desktop-store--width line (car xy) (cdr xy)
                                  (lispm-desktop-store--categories) (lispm-desktop-store--page-items)))))))

(defun lispm-desktop-store--grid-click (event)
  "Act on the click EVENT on the grid: show the category clicked, the page
of the item clicked, or press the button clicked; a click on blank grid
space clears the selection."
  (interactive "e")
  (pcase (lispm-desktop-store--grid-event event)
    (`(category . ,category) (lispm-desktop-store-show-category category))
    (`(item . ,id) (lispm-desktop-store-show-item id))
    (`(button . ,id) (lispm-desktop-store-act id))
    ('nil (lispm-desktop-store--select nil))))

(defun lispm-desktop-store--grid-press (event)
  "Hold the button of an item pressed with the mouse EVENT pushed in while
the mouse stays over it, and press it when the mouse button rises there,
as Mac OS 9's buttons were pressed.  A press elsewhere on the grid waits
for its click."
  (interactive "e")
  (pcase (lispm-desktop-store--grid-event event)
    ((and `(button . ,id) target)
     (let ((buffer (window-buffer (posn-window (event-start event)))))
       (when (lispm-ui-modal-hold
              (lambda (moved) (and (windowp (posn-window (event-start moved)))
                                   (equal (lispm-desktop-store--grid-event moved) target)))
              (lambda (in)
                (with-current-buffer buffer
                  (setq lispm-desktop-store--pressed (and in id))
                  (lispm-desktop-store--render))
                (redisplay t)))
         (lispm-desktop-store-act id))))))

(defun lispm-desktop-store--page-event (event)
  "Return what the mouse EVENT on an item's page is on: (category .
CATEGORY), a category of the list at its left, (link . URL), a link of
its introduction, (item . ID), the item whose page it is, or nil."
  (let* ((position (event-start event))
         (buffer (window-buffer (posn-window position)))
         (xy (posn-object-x-y position))
         (top (and (posn-point position)
                   (get-text-property (posn-point position) 'lispm-desktop-store-top buffer))))
    (if (lispm-desktop-tty-p (window-frame (posn-window position)))
        (and top (get-text-property (posn-point position) 'lispm-desktop-store-hit buffer))
    (when (and top xy)
      (with-current-buffer buffer
        (or (lispm-desktop-store--page-hit top (car xy) (cdr xy) (lispm-desktop-store--categories))
            (when-let* ((row (get-text-property (posn-point position) 'lispm-desktop-store-row))
                        (link (seq-find (pcase-lambda (`(,from ,to ,_)) (<= from (car xy) to))
                                        (plist-get row :links))))
              (cons 'link (nth 2 link)))
            (and (>= (car xy) (car (lispm-desktop-store--grid lispm-desktop-store--width)))
                 (cons 'item lispm-desktop-store--selected))))))))

(defun lispm-desktop-store--page-hit (top x y categories)
  "Return what stands at X, Y of the row of an item's page TOP pixels down
it, listing CATEGORIES at its left: (category . CATEGORY), or nil."
  (lispm-desktop-store--category-hit x (+ top y) categories))

(defun lispm-desktop-store--page-click (event)
  "Act on the click EVENT on an item's page: show the category clicked, or
open the link."
  (interactive "e")
  (pcase (lispm-desktop-store--page-event event)
    (`(category . ,category) (lispm-desktop-store-show-category category))
    (`(link . ,url) (lispm-desktop-store--open-url url))))

(defun lispm-desktop-store--item-items ()
  "Return the menu of the item selected: the File menu's items acting on
it, its button's action first, then its page and Uninstall…."
  (seq-take-while (lambda (item) (not (eq item 'separator))) (lispm-desktop-store--file-items)))

(defun lispm-desktop-store--context-menu (event)
  "Pop up the menu of the item right-clicked by EVENT, on the grid or its
page, which it selects, as Mac OS 9's contextual menus came up on a
Control click."
  (interactive "e")
  (pcase (or (lispm-desktop-store--page-event event) (lispm-desktop-store--grid-event event))
    (`(,(or 'item 'button) . ,id)
     (lispm-desktop-store--select id)
     (pcase-let ((`(,x . ,y) (lispm-desktop-popup-frame-xy event)))
       (lispm-ui-menu (lispm-desktop-store--item-items) x y)))))

(defun lispm-desktop-store--keyboard-menu ()
  "Pop up the menu of the item selected from the keyboard, see
`lispm-desktop-context-menu-function': under its button on the grid,
under its icon on its page."
  (lispm-desktop-store--in-window
   (lambda ()
     (pcase-let ((`(,gx ,columns ,tw) (lispm-desktop-store--grid (or lispm-desktop-store--width 640))))
       (cond
        ;; On a text terminal, under the item's line, at its text.
        ((lispm-desktop-tty-p)
         (let* ((index (if (eq lispm-desktop-store--view 'item) 0
                         (or (seq-position (mapcar #'car (lispm-desktop-store--page-items))
                                           lispm-desktop-store--selected)
                             (user-error (lispm-desktop-tr "Select an item first")))))
                (line (if (eq lispm-desktop-store--view 'item)
                          (text-property-any (point-min) (point-max) 'lispm-desktop-store-top 0)
                        (text-property-any (point-min) (point-max) 'lispm-desktop-store-line
                                           (/ index columns)))))
           (pcase-let ((`(,x . ,y) (lispm-desktop-popup-frame-xy line)))
             ;; Under the item's button, its tile's third line from the bottom.
             (lispm-ui-menu (lispm-desktop-store--item-items)
                            (+ x gx (* (% index columns) tw))
                            (+ y (if (eq lispm-desktop-store--view 'item) 1
                                   (1- (lispm-desktop-store--tile-height))))))))
        ((eq lispm-desktop-store--view 'item)
           (pcase-let ((`(,x . ,y) (lispm-desktop-popup-frame-xy
                                    (text-property-not-all (point-min) (point-max) 'lispm-desktop-store-top nil))))
             (lispm-ui-menu (lispm-desktop-store--item-items) (+ x gx) (+ y 76))))
        (t
         (let ((index (or (seq-position (mapcar #'car (lispm-desktop-store--page-items))
                                        lispm-desktop-store--selected)
                          (user-error (lispm-desktop-tr "Select an item first")))))
           (pcase-let* ((line (text-property-any (point-min) (point-max) 'lispm-desktop-store-line (/ index columns)))
                        (`(,x . ,y) (lispm-desktop-popup-frame-xy line))
                        (`(,bx ,by ,_) (lispm-desktop-store--button-box
                                        (+ gx (* (% index columns) tw)) tw
                                        (car (lispm-desktop-store--action
                                              lispm-desktop-store--selected
                                              (cdr (assq lispm-desktop-store--selected (lispm-desktop-store-items))))))))
             (lispm-ui-menu (lispm-desktop-store--item-items)
                            (+ x bx) (+ y by lispm-ui-button-height))))))))))

(defvar-keymap lispm-desktop-store-grid-map
  :doc "Keymap of the App Store's grid, for the mouse.  The second click of
a double click lands on the item's page the first opened: it does nothing."
  "<down-mouse-1>" #'lispm-desktop-store--grid-press
  "<mouse-1>" #'lispm-desktop-store--grid-click
  "<double-down-mouse-1>" #'ignore
  "<double-mouse-1>" #'ignore
  "<triple-down-mouse-1>" #'ignore
  "<triple-mouse-1>" #'ignore
  "<down-mouse-3>" #'lispm-desktop-store--context-menu
  "<mouse-3>" #'ignore)

(defvar-keymap lispm-desktop-store-page-map
  :doc "Keymap of an item's page, for the mouse: its categories show their
items, the right button pops up the item's menu, and the click after
the one that opened the page does nothing."
  "<down-mouse-1>" #'ignore
  "<mouse-1>" #'lispm-desktop-store--page-click
  "<double-down-mouse-1>" #'ignore
  "<double-mouse-1>" #'ignore
  "<triple-down-mouse-1>" #'ignore
  "<triple-mouse-1>" #'ignore
  "<down-mouse-3>" #'lispm-desktop-store--context-menu
  "<mouse-3>" #'ignore)

;;;;; The window's keys and mode

(defun lispm-desktop-store-close ()
  "Close the App Store's window."
  (interactive)
  (lispm-desktop-app-window-close 'store))

(defun lispm-desktop-store--close-box (_window)
  "Close the App Store's window, from its close box."
  (lispm-desktop-store-close))

(defvar-keymap lispm-desktop-store-mode-map
  :doc "Keymap of the App Store's window."
  :parent button-buffer-map
  "C-f" #'lispm-desktop-store-forward
  "C-b" #'lispm-desktop-store-backward
  "C-n" #'lispm-desktop-store-down
  "C-p" #'lispm-desktop-store-up
  "<right>" #'lispm-desktop-store-forward
  "<left>" #'lispm-desktop-store-backward
  "<down>" #'lispm-desktop-store-down
  "<up>" #'lispm-desktop-store-up
  "n" #'lispm-desktop-store-forward
  "p" #'lispm-desktop-store-backward
  "C-v" #'lispm-desktop-store-next-page
  "M-v" #'lispm-desktop-store-previous-page
  "]" #'lispm-desktop-store-next-page
  "[" #'lispm-desktop-store-previous-page
  "<next>" #'lispm-desktop-store-next-page
  "<prior>" #'lispm-desktop-store-previous-page
  "M-n" #'lispm-desktop-store-next-category
  "M-p" #'lispm-desktop-store-previous-category
  "c" #'lispm-desktop-store-show-category
  "RET" #'lispm-desktop-store-enter
  "SPC" #'lispm-desktop-store-act-selected
  "i" #'lispm-desktop-store-toggle-item
  "DEL" #'lispm-desktop-store-back
  "M-[" (lispm-desktop-graphic-binding #'lispm-desktop-store-back)
  "/" #'lispm-desktop-store-search
  "C-s" #'lispm-desktop-store-search
  "u" #'lispm-desktop-store-update-selected
  "D" #'lispm-desktop-store-uninstall-selected
  "M-m" #'lispm-desktop-store-make-alias-selected
  "." #'lispm-desktop-store-stop-selected
  "l" #'lispm-desktop-store-show-log-selected
  "w" #'lispm-desktop-store-copy-install-command
  "I" #'lispm-desktop-store-install-missing
  "o" #'lispm-desktop-store-open-link
  "+" #'lispm-desktop-store-install-from-url
  "g" #'lispm-desktop-store-check-for-updates
  "q" #'lispm-desktop-store-close
  "M-w" #'lispm-desktop-store-close)

(define-derived-mode lispm-desktop-store-mode lispm-desktop-app-window-mode "App Store"
  "Major mode of the App Store's window: the search field, the categories,
a grid of icons in pages, or an item's page in its place.
\\{lispm-desktop-store-mode-map}"
  ;; Read-only but for the search field, whose text is typed in.
  (setq-local buffer-read-only nil
              line-spacing 0
              lispm-desktop-context-menu-function #'lispm-desktop-store--keyboard-menu
              lispm-desktop-platinum-info #'lispm-desktop-store--placard
              lispm-desktop-platinum-window-title "App Store"
              lispm-desktop-platinum-window-icon (lispm-ui-icon "app-store")
              lispm-desktop-platinum-box-functions (list :close #'lispm-desktop-store--close-box
                                                         :collapse #'lispm-desktop-app-window-collapse-box))
  (add-hook 'window-size-change-functions #'lispm-desktop-store--refit nil t)
  (add-hook 'window-selection-change-functions #'lispm-desktop-store--follow-focus nil t)
  (add-hook 'after-change-functions #'lispm-desktop-store--field-changed nil t)
  (add-hook 'pre-command-hook #'lispm-desktop-store--replace-marked nil t)
  (add-hook 'post-command-hook #'lispm-ui-show-focus nil t)
  (add-hook 'post-command-hook #'lispm-desktop-store--follow-focus nil t)
  ;; The window holds what it shows whole: the wheel turns nothing, and
  ;; what a command scrolled goes back.
  (dolist (function '(mwheel-scroll-up-function mwheel-scroll-down-function
                      mwheel-scroll-left-function mwheel-scroll-right-function))
    (set (make-local-variable function) #'ignore))
  (add-hook 'post-command-hook #'lispm-desktop-store--hold-still nil t)
  (hl-line-mode -1))

(with-eval-after-load 'lispm-desktop-platinum-scroll
  (add-to-list 'lispm-desktop-platinum-scroll-ui-modes 'lispm-desktop-store-mode))

(defun lispm-desktop-store--hold-still ()
  "Show the App Store's buffer from its start in each window showing it,
never scrolled down or sideways, as a command such as \\`C-l' may
have scrolled it; a window rolled up is left as it is.  This is a
buffer-local `post-command-hook' function."
  (dolist (window (get-buffer-window-list nil nil t))
    (unless (lispm-desktop-platinum-rolled-up-height (window-frame window))
      (unless (= (window-start window) (point-min))
        (set-window-start window (point-min)))
      (unless (zerop (window-hscroll window))
        (set-window-hscroll window 0))
      (unless (zerop (window-vscroll window t))
        (set-window-vscroll window 0 t)))))

(defun lispm-desktop-store--scroll-bar (buffer)
  "Say no scroll bar for BUFFER, the App Store's, which never scrolls.
This is one of `lispm-desktop-platinum-scroll-bar-functions'."
  (and (provided-mode-derived-p (buffer-local-value 'major-mode buffer) 'lispm-desktop-store-mode)
       'no))

(lispm-desktop-app-window-define 'store
  :name "App Store" :size '(640 . 640) :roll 'chrome
  :documents 'keep :close #'lispm-desktop-app-window-close-box)

(defun lispm-desktop-store-show ()
  "Open the App Store's window over the desktop.
The catalogs are fetched the first time it opens after Emacs starts."
  (interactive)
  (unless lispm-desktop-store--catalogs
    (lispm-desktop-store--sync-skills-at-start))
  (let* ((buffer (lispm-desktop-store--buffer))
         (empty (zerop (buffer-size buffer))))
    (lispm-desktop-app-window-show 'store :buffer buffer)
    (when empty
      (lispm-desktop-store--render))
    (unless (or lispm-desktop-store--checked lispm-desktop-store--checking)
      (lispm-desktop-store-check-for-updates))))

;;;;; Menus

(defun lispm-desktop-store--file-items ()
  "Return the items of the App Store's File menu."
  (let* ((id (lispm-desktop-store--selected-id))
         (props (and id (cdr (assq id (lispm-desktop-store-items)))))
         (action (and props (lispm-desktop-store--action id props))))
    `((:label ,(or (car action) (lispm-desktop-tr "Get")) :action lispm-desktop-store-act-selected :key "SPC"
              :enabled ,(and (cdr action) t))
      (:label ,(lispm-desktop-tr "Get Info") :action lispm-desktop-store-show-item :key "i"
              :enabled ,(and id (not (lispm-desktop-store--item-page-p))))
      (:label ,(lispm-desktop-tr "Make Alias on Desktop") :action lispm-desktop-store-make-alias-selected :key "M-m"
              :enabled ,(and id (lispm-desktop-store-installed-p id) (fboundp 'lispm-desktop-alias-possible-p)
                             (lispm-desktop-alias-possible-p id)))
      (:label ,(lispm-desktop-tr "Uninstall…") :action lispm-desktop-store-uninstall-selected :key "D"
              :enabled ,(and id (lispm-desktop-store-installed-p id) (not (lispm-desktop-store--busy-p id))))
      ,@(when (and id (fboundp 'lispm-desktop-characters-app-menu-items))
          (lispm-desktop-characters-app-menu-items id))
      (:label ,(lispm-desktop-tr "Stop") :action lispm-desktop-store-stop-selected :key "."
              :enabled ,(and id (lispm-desktop-store--busy-p id)
                             (lispm-desktop-store--stoppable-p (lispm-desktop-store--job id)) t))
      (:label ,(lispm-desktop-tr "Show Log") :action lispm-desktop-store-show-log-selected :key "l"
              :enabled ,(and id (lispm-desktop-store--job id)
                             (buffer-live-p (lispm-desktop-store-job-log (lispm-desktop-store--job id)))))
      (:label ,(lispm-desktop-tr "Install Missing") :action lispm-desktop-store-install-missing :key "I"
              :enabled ,(and props (lispm-desktop-store--needs-to-install props) t))
      (:label ,(lispm-desktop-tr "Copy Install Command") :action lispm-desktop-store-copy-install-command :key "w"
              :enabled ,(and props (lispm-desktop-store--install-commands props) t))
      (:label ,(lispm-desktop-tr "Open Link…") :action lispm-desktop-store-open-link :key "o"
              :enabled ,(and (lispm-desktop-store--page-links) t))
      separator
      (:label ,(lispm-desktop-tr "Install from URL…") :action lispm-desktop-store-install-from-url :key "+")
      (:label ,(lispm-desktop-tr "Check for Updates") :action lispm-desktop-store-check-for-updates :key "g"
              :enabled ,(not lispm-desktop-store--checking))
      separator
      (:label ,(lispm-desktop-tr "Close Window") :action lispm-desktop-store-close :key "q"))))

(defun lispm-desktop-store--view-items ()
  "Return the items of the App Store's View menu: a category each, the one
shown checked; Search, Back, and the pages, the grid's or an item's
page's."
  (with-current-buffer (lispm-desktop-store--buffer)
    (let* ((grid (eq lispm-desktop-store--view 'grid))
           (items (lispm-desktop-store--shown))
           (size (lispm-desktop-store--page-size))
           (page (if grid (lispm-desktop-store--page-of items size) lispm-desktop-store--page-number))
           (pages (if grid (lispm-desktop-store--pages (length items) size) lispm-desktop-store--page-count)))
      `(,@(mapcar (pcase-lambda (`(,category ,name . ,_))
                    (list :label name :action (lambda () (lispm-desktop-store-show-category category))
                          :checked (eq category (lispm-desktop-store--current-category))))
                  (lispm-desktop-store--categories))
        separator
        (:label ,(lispm-desktop-tr "Search…") :action lispm-desktop-store-search :key "/")
        (:label ,(lispm-desktop-tr "Go Back") :action lispm-desktop-store-back :key "DEL"
                :enabled ,(or (not grid) (lispm-desktop-store--searching-p)))
        separator
        (:label ,(lispm-desktop-tr "Previous Page") :action lispm-desktop-store-previous-page :key "M-v"
                :enabled ,(> page 0))
        (:label ,(lispm-desktop-tr "Next Page") :action lispm-desktop-store-next-page :key "C-v"
                :enabled ,(< page (1- pages)))))))

(defun lispm-desktop-store-menus ()
  "Return the App Store's menus, for the menu bar while it is in front."
  `((lispm-desktop-store-file ,(lispm-desktop-tr "File") lispm-desktop-store--file-items)
    (lispm-desktop-store-view ,(lispm-desktop-tr "View") lispm-desktop-store--view-items)))

(provide 'lispm-desktop-store-commands)
;;; lispm-desktop-store-commands.el ends here
