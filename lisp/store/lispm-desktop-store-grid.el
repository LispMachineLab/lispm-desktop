;;; lispm-desktop-store-grid.el --- Grid for Store  -*- lexical-binding: t; -*-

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
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-tty-images)
(require 'lispm-desktop-store-catalog "store/lispm-desktop-store-catalog")
(require 'lispm-desktop-store-job "store/lispm-desktop-store-job")
(require 'lispm-desktop-store-jobs "store/lispm-desktop-store-jobs")
(require 'lispm-desktop-store-maintenance "store/lispm-desktop-store-maintenance")
(require 'lispm-desktop-store-packages "store/lispm-desktop-store-packages")

(defvar lispm-desktop-store--page-number)
(defvar lispm-desktop-store--page-count)
(declare-function lispm-desktop-store-mode "store/lispm-desktop-store-commands" ())
(declare-function lispm-desktop-store--protect "store/lispm-desktop-store-search" (field))
(declare-function lispm-desktop-store-next-page "store/lispm-desktop-store-commands" (&optional back))
(declare-function lispm-desktop-store-previous-page "store/lispm-desktop-store-commands" ())
(declare-function lispm-desktop-store-back "store/lispm-desktop-store-commands" ())
(declare-function lispm-desktop-store-act-selected "store/lispm-desktop-store-commands" ())
(declare-function lispm-desktop-store-uninstall-selected "store/lispm-desktop-store-commands" ())
(declare-function lispm-desktop-store-show-log-selected "store/lispm-desktop-store-commands" ())
(declare-function lispm-desktop-store--install-commands "store/lispm-desktop-store-commands" (props))
(declare-function lispm-desktop-store-install-missing "store/lispm-desktop-store-commands" ())
(declare-function lispm-desktop-store-copy-install-command "store/lispm-desktop-store-commands" ())
(defvar lispm-desktop-store-grid-map)
(defvar lispm-desktop-store-categories)
(defvar lispm-desktop-store-buffer-name)
(defvar lispm-desktop-store--category)
(defvar lispm-desktop-store--filter)
(defvar lispm-desktop-store--selected)
(defvar lispm-desktop-store--grid-page)
(defvar lispm-desktop-store--pressed)
(defvar lispm-desktop-store--width)
(defvar lispm-desktop-store-margin)
(defvar lispm-desktop-store-sidebar-width)
(defvar lispm-desktop-store-category-height)
(defvar lispm-desktop-store-tile-width)
(defvar lispm-desktop-store-tile-height)
(declare-function lispm-desktop--darken "lispm-desktop-surface" (svg))

;;;; The window

(defvar-local lispm-desktop-store--view 'grid
  "What the window shows: `grid', a page of the items of its category or of
its search, or `item', the page of the item selected.")

(defvar-local lispm-desktop-store--drawn nil
  "What the window showed when last drawn, as `lispm-desktop-store--page'
says it, or nil before.")

(defun lispm-desktop-store--page ()
  "Return what the window shows, telling one page from another: `grid', or
\(item . ID) for the page of the item ID."
  (if (eq lispm-desktop-store--view 'item)
      (cons 'item lispm-desktop-store--selected)
    lispm-desktop-store--view))

(defvar-local lispm-desktop-store--height nil
  "The height in pixels the window was drawn for.")

(defvar-local lispm-desktop-store--rows-height nil
  "The height in pixels of the rows over and under the grid, as measured
once drawn: the fonts set it.")

(defvar-local lispm-desktop-store--field nil
  "The overlay over the search field's text, once the window is drawn.")

(defvar-local lispm-desktop-store--field-focused nil
  "Non-nil while the search field was last drawn with the keyboard.")

(defvar-local lispm-desktop-store--search-timer nil
  "The timer showing what the search field holds matches, once typing pauses.")

(defconst lispm-desktop-store-search-delay 0.15
  "Seconds typing in the search field pauses before the grid shows what
the search matches.")

(defvar lispm-desktop-store-field-map)
(defvar lispm-desktop-store-clear-map)
(defvar lispm-desktop-store-page-map)

(defun lispm-desktop-store-open-p ()
  "Return non-nil while the App Store's window is open."
  (lispm-desktop-app-window-open-p 'store))

(defun lispm-desktop-store--buffer ()
  "Return the App Store's buffer, made when missing."
  (or (get-buffer lispm-desktop-store-buffer-name)
      (with-current-buffer (get-buffer-create lispm-desktop-store-buffer-name)
        (lispm-desktop-store-mode)
        (current-buffer))))

(defun lispm-desktop-store--selected-id ()
  "Return the ID of the item selected in the App Store's window, or nil."
  (when-let* ((buffer (get-buffer lispm-desktop-store-buffer-name)))
    (buffer-local-value 'lispm-desktop-store--selected buffer)))

(defun lispm-desktop-store--read-item (prompt &optional predicate)
  "Return the ID of an item PREDICATE accepts: the one selected in the App
Store's window when that is current, else one read with PROMPT."
  (or (and (derived-mode-p 'lispm-desktop-store-mode)
           (let ((id (lispm-desktop-store--selected-id)))
             (and id (or (null predicate) (funcall predicate id)) id)))
      (let* ((items (seq-filter (lambda (item) (or (null predicate) (funcall predicate (car item))))
                                (lispm-desktop-store-items)))
             (choices (mapcar (lambda (item) (cons (car item) (plist-get (cdr item) :name))) items)))
        (unless choices
          (user-error (lispm-desktop-tr "There is nothing to choose from")))
        (if-let* ((chosen (lispm-ui-choose choices nil nil (string-trim-right prompt "[ \t]*:?[ \t]*"))))
            (car chosen)
          (signal 'quit nil)))))

;;;;; What shows

(defun lispm-desktop-store--in-category-p (item category)
  "Return non-nil when ITEM, (ID . PROPERTIES), is one of CATEGORY's."
  (pcase category
    ('all t)
    ('updates (lispm-desktop-store-update-available-p (car item)))
    (_ (eq (lispm-desktop-store--category-of (cdr item)) category))))

(defun lispm-desktop-store--words (filter)
  "Return the words of FILTER, what is searched, in lower case, or nil."
  (and filter (split-string (downcase filter) "[ \t\n]+" t)))

(defun lispm-desktop-store--item-props (item)
  "Return the property list of ITEM, accepting `(ID . PROPS)' or `PROPS'."
  (if (and (consp item) (symbolp (car item)) (not (keywordp (car item))))
      (cdr item)
    item))

(defun lispm-desktop-store--item-i18n-plist (item &optional language)
  "Return the `:i18n' plist of ITEM for LANGUAGE, or nil."
  (let* ((props (lispm-desktop-store--item-props item))
         (lang (or language (lispm-desktop-current-language)))
         (lang-name (and lang (format "%s" lang)))
         (i18n (plist-get props :i18n)))
    (when (and lang-name (proper-list-p i18n))
      (cdr (seq-find (lambda (entry)
                       (and (consp entry)
                            (or (eq (car entry) lang)
                                (equal (format "%s" (car entry)) lang-name))))
                     i18n)))))

(defun lispm-desktop-store-item-subtitle (item)
  "Return ITEM's localized `:subtitle', falling back to English `:subtitle'."
  (let* ((props (lispm-desktop-store--item-props item))
         (localized (plist-get (lispm-desktop-store--item-i18n-plist props) :subtitle)))
    (if (and (stringp localized) (not (string-empty-p localized)))
        localized
      (plist-get props :subtitle))))

(defun lispm-desktop-store-item-description (item)
  "Return ITEM's localized `:description', falling back to `:description'."
  (let* ((props (lispm-desktop-store--item-props item))
         (localized (plist-get (lispm-desktop-store--item-i18n-plist props) :description)))
    (if (and (stringp localized) (not (string-empty-p localized)))
        localized
      (plist-get props :description))))

(defun lispm-desktop-store--search-strings (props)
  "Return all English, keyword, and `:i18n' strings searchable on PROPS."
  (let ((category (lispm-desktop-store--category-of props))
        (parts nil))
    (dolist (str (list (plist-get props :name)
                       (plist-get props :subtitle)
                       (plist-get props :description)
                       (cadr (assq category lispm-desktop-store-categories))
                       (lispm-desktop-store--category-name category)))
      (when (stringp str) (push str parts)))
    (when (proper-list-p (plist-get props :keywords))
      (dolist (kw (plist-get props :keywords))
        (when (stringp kw) (push kw parts))))
    (when (proper-list-p (plist-get props :i18n))
      (dolist (entry (plist-get props :i18n))
        (when (and (consp entry) (proper-list-p (cdr entry)))
          (let ((lprops (cdr entry)))
            (dolist (key '(:name :subtitle :description))
              (when (stringp (plist-get lprops key))
                (push (plist-get lprops key) parts)))
            (when (proper-list-p (plist-get lprops :keywords))
              (dolist (kw (plist-get lprops :keywords))
                (when (stringp kw) (push kw parts))))))))
    (nreverse parts)))

(defun lispm-desktop-store--rank (item words)
  "Return how well ITEM, (ID . PROPERTIES), matches WORDS, each of which it
must hold somewhere: 0 when its name starts with the first, 1 when its
name holds them all, 2 otherwise; nil when one of them is nowhere in its
name, subtitle, description, keywords, `:i18n' fields, or category."
  (let* ((props (cdr item))
         (name (downcase (or (plist-get props :name) "")))
         (loc-name (when-let* ((ln (plist-get (lispm-desktop-store--item-i18n-plist props) :name))
                               ((stringp ln)))
                     (downcase ln)))
         (text (downcase (string-join (lispm-desktop-store--search-strings props) "\n"))))
    (when (seq-every-p (lambda (word) (string-search word text)) words)
      (cond ((or (string-prefix-p (car words) name)
                 (and loc-name (string-prefix-p (car words) loc-name)))
             0)
            ((or (seq-every-p (lambda (word) (string-search word name)) words)
                 (and loc-name (seq-every-p (lambda (word) (string-search word loc-name)) words)))
             1)
            (t 2)))))

(defun lispm-desktop-store--matches-p (item filter)
  "Return non-nil when FILTER is nil, or ITEM holds each of its words, see
`lispm-desktop-store--rank'."
  (let ((words (lispm-desktop-store--words filter)))
    (or (null words) (and (lispm-desktop-store--rank item words) t))))

(defun lispm-desktop-store--searching-p ()
  "Return non-nil while the window shows what a search matches."
  (and (lispm-desktop-store--words lispm-desktop-store--filter) t))

(defun lispm-desktop-store--categories ()
  "Return the categories listed down the window's left: All, those holding
an item, and Updates, as (CATEGORY NAME COUNT), NAME in the language
LispM speaks."
  (let ((items (lispm-desktop-store-items)))
    (delq nil (mapcar (pcase-lambda (`(,category ,name))
                        (let ((count (seq-count (lambda (item) (lispm-desktop-store--in-category-p item category))
                                                items)))
                          (when (or (memq category '(all updates)) (> count 0))
                            (list category (lispm-desktop-tr name) count))))
                      lispm-desktop-store-categories))))

(defun lispm-desktop-store--category-name (category)
  "Return the name of CATEGORY in the language LispM speaks, or nil."
  (when-let* ((name (cadr (assq category lispm-desktop-store-categories))))
    (lispm-desktop-tr name)))

(defun lispm-desktop-store--current-category ()
  "Return the category the list highlights: the one shown, or nil while a
search is."
  (unless (lispm-desktop-store--searching-p)
    lispm-desktop-store--category))

(defun lispm-desktop-store--shown ()
  "Return the items the window shows: those its search matches, the best
first, then by name; without a search, its category's, by name.  A
search looks through every category."
  (let ((words (lispm-desktop-store--words lispm-desktop-store--filter))
        (by-name (lambda (a b) (string-lessp (downcase (plist-get (cdr a) :name))
                                             (downcase (plist-get (cdr b) :name))))))
    (if words
        (mapcar #'cdr (sort (delq nil (mapcar (lambda (item)
                                                (when-let* ((rank (lispm-desktop-store--rank item words)))
                                                  (cons rank item)))
                                              (lispm-desktop-store-items)))
                            (lambda (a b) (if (= (car a) (car b))
                                              (funcall by-name (cdr a) (cdr b))
                                            (< (car a) (car b))))))
      (sort (seq-filter (lambda (item) (lispm-desktop-store--in-category-p item lispm-desktop-store--category))
                        (lispm-desktop-store-items))
            by-name))))

(defun lispm-desktop-store--empty-text ()
  "Return what the grid says when it shows nothing."
  (cond ((lispm-desktop-store--searching-p)
         (lispm-desktop-tr "Nothing matches “%s”." (string-trim lispm-desktop-store--filter)))
        ((eq lispm-desktop-store--category 'updates) (lispm-desktop-tr "Everything is up to date."))
        (t (lispm-desktop-tr "Nothing here yet."))))

(defun lispm-desktop-store--title ()
  "Return what the row over the grid names: the category shown, or Search
Results while a search shows."
  (if (lispm-desktop-store--searching-p)
      (lispm-desktop-tr "Search Results")
    (or (lispm-desktop-store--category-name lispm-desktop-store--category) "")))

;;;;; Geometry (pure)

(defconst lispm-desktop-store-text-categories-width 22
  "Width in cells of the list of categories on a text terminal.")

(defconst lispm-desktop-store-text-icon-size 16
  "Size in pixels the items' icons are drawn at on a text terminal, 2 by 4
pixels a cell.")

(defconst lispm-desktop-store-text-tile-width 20
  "Width in cells of an item of the grid on a text terminal.")

(defun lispm-desktop-store--tile-height ()
  "Return the height in pixels of a line of the grid; on a text terminal,
in lines: an item's icon, its name, subtitle and button, and a blank."
  (if (lispm-desktop-tty-p)
      (+ (cdr (lispm-ui-text-size lispm-desktop-store-text-icon-size)) 4)
    lispm-desktop-store-tile-height))

(defun lispm-desktop-store--grid (width)
  "Return the grid's layout in a window WIDTH pixels wide: (X COLUMNS
TILE-WIDTH), X where it starts, right of the categories.  On a text
terminal the items are listed a line each, see
`lispm-desktop-store--insert-text-grid'."
  (if (lispm-desktop-tty-p)
      (let ((x (+ lispm-desktop-store-text-categories-width 2)))
        (list x (max 1 (/ (- width x 1) lispm-desktop-store-text-tile-width))
              lispm-desktop-store-text-tile-width))
    (let* ((x (+ lispm-desktop-store-margin lispm-desktop-store-sidebar-width lispm-desktop-store-margin))
           (room (max lispm-desktop-store-tile-width (- width x lispm-desktop-store-margin)))
           (columns (max 1 (/ room lispm-desktop-store-tile-width))))
      (list x columns (/ room columns)))))

(defun lispm-desktop-store--categories-height (count)
  "Return the height in pixels of the list of COUNT categories, in lines,
a line each, on a text terminal."
  (if (lispm-desktop-tty-p)
      count
    (+ 2 (* count lispm-desktop-store-category-height))))

(defconst lispm-desktop-store-rows-height 100
  "Height in pixels of the window's rows over and under the grid, their
gaps included: the search field's and the push buttons', until they are
drawn and measured, see `lispm-desktop-store--rows-height'.")

(defun lispm-desktop-store--page-lines (height categories &optional rows)
  "Return how many lines a page of the grid takes in a window HEIGHT pixels
tall: as many as fit between the rows over and under it, ROWS pixels
tall, by default `lispm-desktop-store-rows-height'; at least one, and
enough for the list of CATEGORIES, a count, beside them."
  (let ((tile (lispm-desktop-store--tile-height))
        ;; Until they are measured, the rows take some lines of text.
        (rows (or rows (if (lispm-desktop-tty-p) 6 lispm-desktop-store-rows-height))))
    (max 1
         (ceiling (lispm-desktop-store--categories-height categories) (float tile))
         (/ (- height rows) tile))))

(defun lispm-desktop-store--pages (count size)
  "Return how many pages COUNT items take, SIZE of them a page; one at least."
  (max 1 (ceiling count (float size))))

(defun lispm-desktop-store--button-box (x width label)
  "Return where the button reading LABEL of the item drawn at X, WIDTH
pixels wide, stands: (X Y WIDTH), Y from the top of the item's line."
  (let ((w (lispm-ui-push-button-width label)))
    (list (+ x (/ (- width w) 2)) 84 w)))

(defun lispm-desktop-store--category-hit (x y categories)
  "Return (category . CATEGORY) when X, Y falls on one of CATEGORIES, as the
list down the window's left shows them, Y from the list's top; else nil."
  (when (and (>= x lispm-desktop-store-margin)
             (< x (+ lispm-desktop-store-margin lispm-desktop-store-sidebar-width)))
    (let ((index (floor (1- y) lispm-desktop-store-category-height)))
      (when (and (>= y 1) (< index (length categories)))
        (cons 'category (car (nth index categories)))))))

(defun lispm-desktop-store--hit (width line x y categories items)
  "Return what stands at X, Y of the grid's LINE, the window WIDTH pixels
wide, listing CATEGORIES beside ITEMS, those of the page shown: (category
. CATEGORY), (button . ID), the button of the item ID, (item . ID), or
nil.  The progress bar standing in place of a button is the item's."
  (pcase-let* ((`(,gx ,columns ,tw) (lispm-desktop-store--grid width)))
    (cond
     ((< x (+ lispm-desktop-store-margin lispm-desktop-store-sidebar-width))
      (lispm-desktop-store--category-hit x (+ (* line lispm-desktop-store-tile-height) y) categories))
     ((>= x gx)
      (let* ((column (floor (- x gx) tw))
             (item (and (< column columns) (nth (+ (* line columns) column) items))))
        (when item
          (pcase-let ((`(,bx ,by ,bw) (lispm-desktop-store--button-box
                                       (+ gx (* column tw)) tw
                                       (car (lispm-desktop-store--action (car item) (cdr item))))))
            (if (and (not (lispm-desktop-store--busy-p (car item)))
                     (lispm-ui-modal-inside-p (list bx by bw lispm-ui-button-height) x y))
                (cons 'button (car item))
              (cons 'item (car item))))))))))

;;;;; Pages of the grid

(defun lispm-desktop-store--page-size ()
  "Return how many items a page of the grid holds, in the window as last
drawn."
  (* (nth 1 (lispm-desktop-store--grid (or lispm-desktop-store--width 640)))
     (lispm-desktop-store--page-lines (or lispm-desktop-store--height 600)
                                      (length (lispm-desktop-store--categories))
                                      lispm-desktop-store--rows-height)))

(defun lispm-desktop-store--page-of (items size)
  "Return which page of ITEMS, SIZE of them a page, shows on the grid,
the first counted 0: the page holding the item selected when one is,
else `lispm-desktop-store--grid-page'."
  (if-let* ((index (and lispm-desktop-store--selected
                        (seq-position (mapcar #'car items) lispm-desktop-store--selected))))
      (/ index size)
    (min (max 0 lispm-desktop-store--grid-page)
         (1- (lispm-desktop-store--pages (length items) size)))))

(defun lispm-desktop-store--page-items ()
  "Return the items of the grid's page shown: the one holding the item
selected."
  (let* ((items (lispm-desktop-store--shown))
         (size (lispm-desktop-store--page-size)))
    (seq-take (nthcdr (* size (lispm-desktop-store--page-of items size)) items) size)))

;;;;; Drawing

(defun lispm-desktop-store--selected-face ()
  "Return the colours of what is selected: the light highlight colour, as
Mac OS 9 drew a selected name, and whichever of the theme's text and
background colours reads on it, as (:background COLOR :foreground COLOR)."
  (let ((highlight (or (lispm-ui-color :thumb-light)
                       (lispm-ui-color :highlight))))
    `(:background ,highlight
      :foreground ,(lispm-ui-legible highlight
                                                    (lispm-ui-color :text)
                                                    (lispm-ui-color :content)))))

(defun lispm-desktop-store--fit (text width face)
  "Return TEXT in FACE, shortened to WIDTH pixels."
  (lispm-desktop-platinum-fit (propertize text 'face face) (max 0 width)))

(defun lispm-desktop-store--darkened (file)
  "Return the SVG document of the icon FILE darkened, as Mac OS 9 darkened
a selected icon."
  (lispm-ui-svg-dom
   nil (lispm-desktop--darken (with-temp-buffer
                                (insert-file-contents file)
                                (buffer-string)))))

(defun lispm-desktop-store--draw-categories (svg palette categories current top)
  "Draw on SVG the list of CATEGORIES, CURRENT highlighted, from TOP down.
The list is drawn whole on every line of the grid, each line moving it
up by the lines above, so that together they show it once."
  (let* ((x lispm-desktop-store-margin)
         (w lispm-desktop-store-sidebar-width)
         (rh lispm-desktop-store-category-height)
         (face 'lispm-ui-list)
         (small 'lispm-ui-small)
         (selected (lispm-desktop-store--selected-face)))
    (lispm-ui-svg-fill svg x top w (lispm-desktop-store--categories-height (length categories))
                                  (plist-get palette :outline))
    (lispm-ui-svg-fill svg (1+ x) (1+ top) (- w 2) (* rh (length categories))
                                  (plist-get palette :content))
    (seq-do-indexed
     (pcase-lambda (`(,category ,name ,count) index)
       (let* ((y (+ top 1 (* index rh)))
              (on (eq category current))
              (ink (if on (plist-get selected :foreground) (plist-get palette :text)))
              (number (format "%d" count)))
         (when on
           (lispm-ui-svg-fill svg (1+ x) y (- w 2) rh (plist-get selected :background)))
         ;; Shortened to leave room for its count, as a translation may be long.
         (lispm-ui-svg-content
          svg (lispm-desktop-store--fit name (- w 22 (lispm-ui-text-width number small)) face)
          (+ x 8) y rh ink face)
         (lispm-ui-svg-content
          svg number (- (+ x w) 8 (lispm-ui-text-width number small)) y rh
          (if on ink (lispm-ui-grey palette #x77)) small)))
     categories)))

(defun lispm-desktop-store--disabled-help (props)
  "Return tooltip text when PROPS's Get button is disabled by a missing program."
  (when-let* ((program (lispm-desktop-store--missing-program props)))
    (lispm-desktop-tr "Requires %s on PATH" program)))

(defun lispm-desktop-store--tile (item)
  "Return what the grid draws of ITEM, (ID . PROPERTIES), as a plist: its
:icon, :name, :subtitle, its button's :label, whether it is :enabled and
:pressed, and whether it is :selected.  While it is installed or
updated, or waits to be, :progress is how far, and its button is not
drawn; the subtitle says what it is doing, or that it failed."
  (pcase-let* ((`(,id . ,props) item)
               (`(,label . ,action) (lispm-desktop-store--action id props))
               (job (lispm-desktop-store--job id)))
    (list :id id :icon (lispm-desktop-store--icon props t) :name (plist-get props :name)
          :subtitle (cond ((null job)
                           (or (lispm-desktop-store-item-subtitle props)
                               (lispm-desktop-store--category-name (lispm-desktop-store--category-of props))))
                          ((eq (lispm-desktop-store-job-state job) 'failed)
                           (if (eq (lispm-desktop-store-job-action job) 'install)
                               (lispm-desktop-tr "Could not install")
                             (lispm-desktop-tr "Could not update")))
                          (t (concat (lispm-desktop-tr
                                      (nth 1 (assq (lispm-desktop-store-job-stage job) lispm-desktop-store-stages)))
                                     "…")))
          :progress (and (lispm-desktop-store--busy-p id)
                         ;; Steps of a hundredth: no more images than that.
                         (/ (round (* 100 (lispm-desktop-store-job-fraction job))) 100.0))
          :label label :enabled (and action t)
          :help (and (not action) (lispm-desktop-store--disabled-help props))
          :pressed (eq id lispm-desktop-store--pressed)
          :selected (eq id lispm-desktop-store--selected))))

(defun lispm-desktop-store--progress-box (x width)
  "Return where the progress bar of the item drawn at X, WIDTH pixels wide,
stands, in place of its button: (X Y WIDTH), Y from the top of the line."
  (let ((w (min 120 (- width 20))))
    (list (+ x (/ (- width w) 2))
          (+ 84 (/ (- lispm-ui-button-height lispm-desktop-platinum-progress-height) 2))
          w)))

(defun lispm-desktop-store--draw-icon (svg file x y size &optional darkened)
  "Draw the icon FILE on SVG at X, Y, SIZE pixels square, DARKENED as Mac OS
9 darkened an icon selected."
  (cond ((not (file-readable-p file)))
        ((not (string-suffix-p ".svg" file))
         (lispm-ui-svg-emacs-image svg (create-image file) x y size size))
        (darkened
         (when-let* ((dom (lispm-desktop-store--darkened file)))
           (lispm-ui-svg-embed svg dom x y size size)))
        (t (lispm-ui-svg-icon svg file x y size))))

(defun lispm-desktop-store--draw-tile (svg palette tile x width)
  "Draw TILE, as `lispm-desktop-store--tile' makes it, on SVG at X, WIDTH
pixels wide: its icon, darkened when selected, its name, highlighted
when selected, its subtitle and its button, or its progress bar."
  (let* ((center (+ x (/ width 2)))
         (selected (plist-get tile :selected))
         (highlight (lispm-desktop-store--selected-face))
         (face 'lispm-ui-list)
         (small 'lispm-ui-small))
    (lispm-desktop-store--draw-icon svg (lispm-ui-icon-file (plist-get tile :icon))
                                    (- center 16) 8 32 selected)
    (let* ((name (lispm-desktop-store--fit (plist-get tile :name) (- width 10) face))
           (w (lispm-ui-text-width name face))
           (nx (- center (/ w 2))))
      (when selected
        (lispm-ui-svg-fill svg (- nx 3) 44 (+ w 6) 16 (plist-get highlight :background)))
      (lispm-ui-svg-content svg name nx 44 16
                                            (if selected (plist-get highlight :foreground) (plist-get palette :text))
                                            face))
    (when-let* ((subtitle (plist-get tile :subtitle)))
      (let* ((text (lispm-desktop-store--fit subtitle (- width 10) small))
             (w (lispm-ui-text-width text small)))
        (lispm-ui-svg-content svg text (- center (/ w 2)) 61 14
                                              (lispm-ui-grey palette #x66) small)))
    (if-let* ((progress (plist-get tile :progress)))
        (pcase-let ((`(,px ,py ,pw) (lispm-desktop-store--progress-box x width)))
          (lispm-desktop-platinum-svg-progress-bar svg px py pw progress palette))
      (pcase-let ((`(,bx ,by ,bw) (lispm-desktop-store--button-box x width (plist-get tile :label))))
        (lispm-ui-svg-push-button svg bx by palette (plist-get tile :label) bw
                                                  :state (cond ((not (plist-get tile :enabled)) 'disabled)
                                                               ((plist-get tile :pressed) 'pressed)))))))

(defun lispm-desktop-store--draw-line (palette width line categories current tiles empty)
  "Return an SVG of the grid's LINE, WIDTH pixels wide, in PALETTE: its
part of the list of CATEGORIES, CURRENT highlighted, and TILES, its
items as `lispm-desktop-store--tile' makes them; EMPTY, when non-nil,
says why there are none."
  (pcase-let* ((`(,gx ,_ ,tw) (lispm-desktop-store--grid width))
               (height lispm-desktop-store-tile-height)
               (svg (svg-create width height)))
    (lispm-ui-svg-fill svg 0 0 width height (plist-get palette :chrome))
    (lispm-desktop-store--draw-categories svg palette categories current (- (* line height)))
    (seq-do-indexed (lambda (tile column)
                      (lispm-desktop-store--draw-tile svg palette tile (+ gx (* column tw)) tw))
                    tiles)
    (when empty
      (let* ((face 'lispm-ui-list)
             (w (lispm-ui-text-width empty face)))
        (lispm-ui-svg-content
         svg empty (+ gx (/ (- width gx lispm-desktop-store-margin w) 2)) 40 16
         (lispm-ui-grey palette #x66) face)))
    svg))

(defun lispm-desktop-store--text-category (category)
  "Return CATEGORY, as `lispm-desktop-store--categories' lists it, as a line
of the list of categories on a text terminal: its name and count, the
one shown highlighted, carrying (category . KEY) as its
`lispm-desktop-store-hit' property; nil a blank as wide, then the rule
between the list and what is beside it."
  (concat (if-let* ((category category))
              (pcase-let* ((`(,key ,name ,count) category)
                           (number (format "%d" count))
                           (left lispm-desktop-store-text-categories-width))
                (propertize (concat " " (truncate-string-to-width
                                         name (- left 3 (length number)) nil ?\s "…")
                                    number " ")
                            'face (if (eq key (lispm-desktop-store--current-category))
                                      (lispm-desktop-store--selected-face)
                                    'lispm-ui-list)
                            'lispm-desktop-store-hit (cons 'category key)))
            (make-string (1- lispm-desktop-store-text-categories-width) ?\s))
          (propertize " │ " 'face `(:foreground ,(lispm-ui-color :muted)))))

(defun lispm-desktop-store--text-progress (fraction)
  "Return a progress bar filled to FRACTION, as text eleven cells wide."
  (let ((done (round (* 6 (max 0 (min 1 fraction))))))
    (concat (make-string done ?█) (make-string (- 6 done) ?░)
            (format " %3d%%" (round (* 100 fraction))))))

(defun lispm-desktop-store--insert-text-grid (width height)
  "Insert the categories and the page of the grid on a text terminal, as
text WIDTH cells wide and as many lines as a page of HEIGHT lines takes:
the categories down the left, a line each, and beside them the items in
rows, each its icon drawn in cells, see
`lispm-ui-icon-picture', over its name, its subtitle and
its button, or how far it is installed; the item selected is darkened
and its name highlighted.  Each part carries what it is as its
`lispm-desktop-store-hit' property, as `lispm-desktop-store--hit' says
it: (category . CATEGORY), (item . ID) or (button . ID)."
  (pcase-let* ((`(,_ ,columns ,tile-width) (lispm-desktop-store--grid width))
               (categories (lispm-desktop-store--categories))
               (items (lispm-desktop-store--page-items))
               (empty (and (null items) (lispm-desktop-store--empty-text)))
               (dim `(:foreground ,(lispm-ui-color :muted)))
               (size lispm-desktop-store-text-icon-size)
               (icon-lines (cdr (lispm-ui-text-size size)))
               (background (lispm-ui-color :chrome))
               (tile (lispm-desktop-store--tile-height))
               (tiles (mapcar #'lispm-desktop-store--tile items)))
    (dotimes (row (lispm-desktop-store--page-lines height (length categories)
                                                   lispm-desktop-store--rows-height))
      (let ((pieces nil))
        (seq-do-indexed
         (lambda (tile column)
           (let* ((id (plist-get tile :id))
                  (left (* column tile-width))
                  (item (cons 'item id))
                  (picture (or (lispm-desktop-tty-images-blank
                                (cons 'tile id) (plist-get tile :icon) (plist-get tile :selected)
                                (car (lispm-ui-text-size size)) icon-lines)
                               (lispm-ui-icon-picture (plist-get tile :icon) size
                                                      (plist-get tile :selected) background)
                               (list (substring-no-properties
                                      (lispm-ui-icon (plist-get tile :icon))))))
                  (button (if-let* ((progress (plist-get tile :progress)))
                              (lispm-desktop-store--text-progress progress)
                            (lispm-ui-text-button
                             (concat " " (plist-get tile :label) " ")
                             (cond ((not (plist-get tile :enabled)) 'disabled)
                                   ((plist-get tile :pressed) 'pressed)))))
                  (centred (lambda (line string &rest properties)
                             (let ((string (truncate-string-to-width string (- tile-width 2) nil nil "…")))
                               (push (list line (+ left (max 0 (/ (- tile-width (string-width string)) 2)))
                                           (apply #'propertize string properties))
                                     pieces)))))
             (seq-do-indexed (lambda (line index)
                               (funcall centred (+ index (- icon-lines (length picture))) line
                                        'lispm-desktop-store-hit item))
                             picture)
             (funcall centred icon-lines (concat " " (plist-get tile :name) " ")
                      'face (if (plist-get tile :selected)
                                `(:inherit ,(lispm-desktop-store--selected-face) :weight bold)
                              '(:inherit lispm-ui-list :weight bold))
                      'lispm-desktop-store-hit item)
             (funcall centred (1+ icon-lines) (or (plist-get tile :subtitle) "")
                      'face dim 'lispm-desktop-store-hit item)
             (apply centred (+ 2 icon-lines) button
                    'lispm-desktop-store-hit (cons 'button id)
                    (when-let* ((help (plist-get tile :help)))
                      (list 'help-echo help)))))
         (seq-take (nthcdr (* row columns) tiles) columns))
        (when (and empty (= row 0))
          (push (list 0 1 (propertize empty 'face dim)) pieces))
        (seq-do-indexed
         (lambda (text line)
           (let ((start (point)))
             (insert (lispm-desktop-store--text-category (nth (+ (* row tile) line) categories)) text)
             (add-text-properties start (point) (list 'lispm-desktop-store-line row
                                                      'keymap lispm-desktop-store-grid-map
                                                      'pointer 'arrow))
             (insert "\n")))
         (lispm-ui-text-compose (* columns tile-width) tile pieces))))))

(defun lispm-desktop-store--insert-grid (width height)
  "Insert the categories and the page of the grid holding the item
selected, the window WIDTH by HEIGHT pixels: a line of items each, drawn
as one image, as many lines as a page takes, so that the push buttons
under them stay where they are from page to page.  On a text terminal
it is text, see `lispm-desktop-store--insert-text-grid'."
  (if (lispm-desktop-tty-p)
      (lispm-desktop-store--insert-text-grid width height)
    (lispm-desktop-store--insert-image-grid width height)))

(defun lispm-desktop-store--grid-help-echo (window object pos)
  "Return hover tooltip for disabled Get buttons on grid line at POS in WINDOW."
  (when (and (windowp window) (bufferp object))
    (pcase-let ((`(,frame ,px . ,py) (mouse-pixel-position)))
      (when (and (eq frame (window-frame window)) (numberp px) (numberp py))
        (with-current-buffer object
          (when-let* ((line (get-text-property pos 'lispm-desktop-store-line))
                      (edges (window-inside-pixel-edges window))
                      (rx (- px (nth 0 edges)))
                      (ry (mod (max 0 (- py (nth 1 edges))) lispm-desktop-store-tile-height)))
            (pcase (lispm-desktop-store--hit lispm-desktop-store--width line rx ry
                                             (lispm-desktop-store--categories)
                                             (lispm-desktop-store--page-items))
              (`(button . ,id)
               (lispm-desktop-store--disabled-help
                (cdr (assq id (lispm-desktop-store-items))))))))))))

(defun lispm-desktop-store--insert-image-grid (width height)
  "Insert the categories and the page of the grid as images, the window
WIDTH by HEIGHT pixels, see `lispm-desktop-store--insert-grid'."
  (pcase-let* ((`(,_ ,columns ,_) (lispm-desktop-store--grid width))
               (categories (lispm-desktop-store--categories))
               (items (lispm-desktop-store--page-items))
               (empty (and (null items) (lispm-desktop-store--empty-text)))
               (current (lispm-desktop-store--current-category)))
    (dotimes (line (lispm-desktop-store--page-lines height (length categories)
                                                    lispm-desktop-store--rows-height))
      (let ((tiles (mapcar #'lispm-desktop-store--tile
                           (seq-take (nthcdr (* line columns) items) columns)))
            (empty (and (= line 0) empty)))
        (insert (propertize " " 'display
                            (lispm-ui-image
                             (list 'store-line width line categories current tiles empty)
                             (lambda ()
                               (lispm-desktop-store--draw-line lispm-ui-current-palette width line
                                                               categories current tiles empty)))
                            'lispm-desktop-store-line line
                            'help-echo #'lispm-desktop-store--grid-help-echo
                            'keymap lispm-desktop-store-grid-map
                            'pointer 'arrow)
                "\n")))))

(defun lispm-desktop-store--button-width (label &optional default)
  "Return the width in pixels a push button reading LABEL takes on its line,
its rings' room included: the default button's ring too when DEFAULT.
On a text terminal, the cells it takes."
  (or (and (lispm-desktop-tty-p)
           (string-width (lispm-ui-image-of (lispm-ui-push-button label))))
      (ignore-errors
        (car (image-size (lispm-ui-image-of
                          (lispm-ui-push-button label :default default))
                         t)))
      (+ (lispm-ui-push-button-width label) (if default 16 10))))

;;;;; The rows over and under the grid

(defun lispm-desktop-store--insert-field ()
  "Insert the search field's text, the search, at point; return where it
stands, (START . END).  Its overlay is put over it once the whole window
is drawn, see `lispm-desktop-store--protect'."
  (let ((start (point)))
    (insert (or lispm-desktop-store--filter ""))
    (cons start (point))))

(defun lispm-desktop-store--insert-top (width)
  "Insert the row over the grid, the window WIDTH pixels wide: the search
field, over the categories; then what the grid shows, or on an item's
page Go Back; and Check for Updates.  Return where the field's text is, as
`lispm-desktop-store--insert-field' does."
  (unless (lispm-desktop-tty-p)
    (insert (propertize " " 'display '(space :height (8))) "\n"))
  (let* ((label (lispm-desktop-tr "Check for Updates"))
         (gx (car (lispm-desktop-store--grid width)))
         (margin (lispm-desktop-px lispm-desktop-store-margin))
         (right (+ margin (lispm-desktop-store--button-width label)))
         field)
    (insert (propertize " " 'display `(space :width (,margin))))
    (setq field (lispm-desktop-store--insert-field))
    (insert (propertize " " 'display `(space :align-to (,gx))))
    (if (eq lispm-desktop-store--view 'item)
        (lispm-ui-insert-push-button (lispm-desktop-tr "Go Back") #'lispm-desktop-store-back
                                     :help (lispm-desktop-tr "Go back to the items"))
      (insert (lispm-desktop-store--fit (lispm-desktop-store--title) (- width gx right (lispm-desktop-px 12))
                                        '(:inherit lispm-ui-list :weight bold))))
    (insert (propertize " " 'display `(space :align-to ,(lispm-desktop-align-right right))))
    (lispm-ui-insert-push-button label #'lispm-desktop-store-check-for-updates
                                 :help (lispm-desktop-tr "Fetch the catalogs again")
                                 :disabled lispm-desktop-store--checking)
    (insert "\n" (if (lispm-desktop-tty-p) "" (concat (propertize " " 'display '(space :height (8))) "\n")))
    field))

(defun lispm-desktop-store--insert-row (left right)
  "Insert a row of push buttons, LEFT from the window's left edge and RIGHT
flush with its right edge, each (LABEL COMMAND DISABLED DEFAULT), or a
string, said between them.  Where the window is too narrow for both,
RIGHT goes on a line of its own under LEFT."
  (let* ((gap (lispm-desktop-px 10))
         (margin (lispm-desktop-px lispm-desktop-store-margin))
         (face 'lispm-ui-list)
         (width (lambda (button)
                  (if (stringp button)
                      (lispm-ui-text-width button face)
                    (lispm-desktop-store--button-width (car button) (nth 3 button)))))
         (room-of (lambda (buttons)
                    (+ (apply #'+ (mapcar width buttons)) (* gap (max 0 (1- (length buttons)))))))
         (room (funcall room-of right))
         (insert-all
          (lambda (buttons)
            (seq-do-indexed
             (lambda (button index)
               (when (> index 0)
                 (insert (lispm-desktop-platinum-space gap)))
               (pcase button
                 ((pred stringp) (insert (propertize button 'face face)))
                 (`(,label ,command ,disabled . ,rest)
                  (lispm-ui-insert-push-button label (lambda () (call-interactively command))
                                               :disabled disabled
                                               :default (car rest)
                                               :help (nth 1 rest)))))
             buttons))))
    (unless (lispm-desktop-tty-p)
      (insert (propertize " " 'display '(space :height (6))) "\n"))
    (insert (lispm-desktop-platinum-space margin))
    (funcall insert-all left)
    (when (and left right lispm-desktop-store--width
               (> (+ margin (funcall room-of left) gap room margin) lispm-desktop-store--width))
      (insert "\n"))
    (insert (propertize " " 'display `(space :align-to ,(lispm-desktop-align-right (+ margin room)))))
    (funcall insert-all right)
    (insert "\n")))

(defun lispm-desktop-store--pager (page pages)
  "Return Previous and Next with the page between, as
`lispm-desktop-store--insert-row' takes them, PAGE of PAGES shown, the
first 0; nil when there is one page."
  (when (> pages 1)
    `((,(lispm-desktop-tr-in "page" "Previous") lispm-desktop-store-previous-page ,(= page 0))
      ,(lispm-desktop-tr "Page %d of %d" (1+ page) pages)
      (,(lispm-desktop-tr-in "page" "Next") lispm-desktop-store-next-page ,(= page (1- pages))))))

(defun lispm-desktop-store--insert-buttons ()
  "Insert the push buttons under the grid: Install from URL…, and, while
there are pages, Previous and Next with the page between; under an
item's page, its buttons, see `lispm-desktop-store--item-buttons', and
Previous and Next while it takes pages."
  (if (eq lispm-desktop-store--view 'item)
      (lispm-desktop-store--insert-row
       (lispm-desktop-store--pager lispm-desktop-store--page-number lispm-desktop-store--page-count)
       (lispm-desktop-store--item-buttons))
    (let* ((items (lispm-desktop-store--shown))
           (size (lispm-desktop-store--page-size)))
      (lispm-desktop-store--insert-row
       `((,(lispm-desktop-tr "Install from URL…") lispm-desktop-store-install-from-url nil))
       (lispm-desktop-store--pager (lispm-desktop-store--page-of items size)
                                   (lispm-desktop-store--pages (length items) size))))))

(defun lispm-desktop-store--item-buttons ()
  "Return the push buttons under the selected item's page, as
`lispm-desktop-store--insert-row' takes them: Show Log for an item that
failed to install or update, Install Missing for one whose needs the
Installer installs, Copy Install Command for one whose program it does
not, Uninstall…, and the item's button, Get, Open, Update, Stop or Try
Again, the default."
  (let* ((id lispm-desktop-store--selected)
         (props (and id (cdr (assq id (lispm-desktop-store-items)))))
         (action (and props (lispm-desktop-store--action id props)))
         (job (and id (lispm-desktop-store--job id))))
    `(,@(when (and job (eq (lispm-desktop-store-job-state job) 'failed)
                   (buffer-live-p (lispm-desktop-store-job-log job)))
          `((,(lispm-desktop-tr "Show Log") lispm-desktop-store-show-log-selected nil)))
      ,@(cond ((and props (lispm-desktop-store--needs-to-install props))
               `((,(lispm-desktop-tr "Install Missing") lispm-desktop-store-install-missing nil)))
              ((and props (lispm-desktop-store--install-commands props))
               `((,(lispm-desktop-tr "Copy Install Command") lispm-desktop-store-copy-install-command nil))))
      (,(lispm-desktop-tr "Uninstall…") lispm-desktop-store-uninstall-selected
       ,(not (and id (lispm-desktop-store-installed-p id) (not (lispm-desktop-store--busy-p id)))))
      (,(or (car action) (lispm-desktop-tr "Get")) lispm-desktop-store-act-selected
       ,(not (cdr action)) t ,(and props (not (cdr action)) (lispm-desktop-store--disabled-help props))))))

(provide 'lispm-desktop-store-grid)
;;; lispm-desktop-store-grid.el ends here
