;;; lispm-desktop-settings-preferences.el --- Preferences for Settings  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-settings.el.

;;; Code:

(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-proxy)
(require 'lispm-desktop-i18n)

(declare-function lispm-desktop-settings--truncate "settings/lispm-desktop-settings-updates" (text width))
(defvar lispm-desktop-color)
(defvar lispm-desktop-picture)
(defvar lispm-desktop-picture-position)
(defvar lispm-browser-home-url)
(defvar lispm-browser-search-url)
(defvar lispm-browser-history-size)
(declare-function lispm-desktop-settings--browser-p "lispm-desktop-settings" ())
(declare-function lispm-desktop-settings--render "lispm-desktop-settings" ())
(declare-function lispm-desktop-choose-picture "lispm-desktop-surface" (file))
(declare-function lispm-desktop-remove-picture "lispm-desktop-surface" ())
(declare-function lispm-desktop-arrange-icons "lispm-desktop-surface" ())
(declare-function lispm-desktop--color "lispm-desktop-surface" ())
(declare-function lispm-desktop--hex-color "lispm-desktop-surface" (color))
(declare-function lispm-browser-history "lispm-browser-places" ())
(declare-function lispm-browser-clear-history "lispm-browser-places" ())
(declare-function lispm-browser-bookmarks "lispm-browser-places" ())
(declare-function lispm-desktop-browser-edit-bookmarks "lispm-desktop-browser-places" ())
(declare-function lispm-browser-proxy-followed-p "lispm-browser-proxy" ())

;;;; Controls
;;
;; Radio buttons and push buttons are drawn as Mac OS 9's, in the theme's
;; colours.  Both are text buttons: Tab moves between them, ringing the one
;; reached in the focus colour, and Return or Space presses it.

(defun lispm-desktop-settings--heading-indent ()
  "Return the blank before a heading."
  (propertize " " 'display `(space :width (,(lispm-desktop-px 12)))))

(defun lispm-desktop-settings--indent ()
  "Return the blank before a row of settings."
  (propertize " " 'display `(space :width (,(lispm-desktop-px 24)))))

(defun lispm-desktop-settings--under-label (control)
  "Return the blank before a line under the label of a CONTROL, `radio' or
`check-box', so that the line starts where the label does: after the
control, 16 or 18 pixels wide with the room for its ring."
  (concat (lispm-desktop-settings--indent)
          (propertize " " 'display `(space :width (,(if (lispm-desktop-tty-p) 3
                                                      (if (eq control 'radio) 16 18)))))
          " "))

(defun lispm-desktop-settings--radio-button (label on action help)
  "Insert a radio button named LABEL, ON or off, calling ACTION when pressed.
HELP describes it."
  (lispm-ui-insert-radio-button
   label on (lambda () (funcall action) (lispm-desktop-settings--render)) :help help))

(defun lispm-desktop-settings--radio (label on action &optional note gap)
  "Insert a radio button named LABEL, ON or off, running ACTION when pressed.
Show NOTE after it in dimmed text.  GAP overrides the two spaces before NOTE."
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--radio-button label on action (lispm-desktop-tr "Choose %s" label))
  (when note
    (insert (or gap "  ") (propertize note 'face 'shadow)))
  (insert "\n"))

(defun lispm-desktop-settings--check-box (label on action &optional note)
  "Insert a check box named LABEL, checked when ON, running ACTION when
pressed, NOTE after it in the dimmed text."
  (insert (lispm-desktop-settings--indent))
  (lispm-ui-insert-check-box
   label on (lambda () (funcall action) (lispm-desktop-settings--render))
   :help (if on (lispm-desktop-tr "Turn off: %s" label) (lispm-desktop-tr "Turn on: %s" label)))
  (when note
    (insert "  " (propertize note 'face 'shadow)))
  (insert "\n"))

(defun lispm-desktop-settings--sub-check-box (label on action &optional disabled note)
  "Insert an indented subordinate check box named LABEL, checked when ON.
Run ACTION when pressed, or render dimmed when DISABLED is non-nil;
show NOTE after it in the dimmed text."
  (insert (lispm-desktop-settings--under-label 'check-box))
  (lispm-ui-insert-check-box
   label on (lambda () (funcall action) (lispm-desktop-settings--render))
   :disabled disabled
   :help (if on (lispm-desktop-tr "Turn off: %s" label) (lispm-desktop-tr "Turn on: %s" label)))
  (when note
    (insert "  " (propertize note 'face 'shadow)))
  (insert "\n"))

(defun lispm-desktop-settings--icon-button (icon label action help)
  "Insert, centred, a bevel button holding ICON, a 32-pixel icon's name,
LABEL under it, running ACTION when pressed; HELP describes it.
Return, Space and the mouse press it as a push button."
  (let ((half (if (lispm-desktop-tty-p)
                  (/ (string-width (lispm-desktop-platinum-icon-button icon nil nil)) 2)
                (/ (+ (car lispm-desktop-platinum-icon-button-size) 6) 2))))
    (insert (propertize " " 'display `(space :align-to (- center (,half)))))
    (lispm-desktop-platinum-insert-icon-button
     icon label (lambda () (funcall action) (lispm-desktop-settings--render)) :help help)
    (insert "\n")
    (let ((label (propertize label 'face 'bold)))
      (insert (propertize " " 'display `(space :align-to (- center (,(/ (string-pixel-width label) 2)))))
              label "\n"))))

(defun lispm-desktop-settings--button (label action &optional help)
  "Insert a push button named LABEL running ACTION when pressed; HELP
describes it."
  (lispm-ui-insert-push-button
   label (lambda () (funcall action) (lispm-desktop-settings--render))
   :help (or help label)))

(defun lispm-desktop-settings--heading (title)
  "Insert the heading TITLE of a group of settings.
The group runs to the next heading; once the panel is drawn, it is framed
in a group box titled TITLE, see `lispm-desktop-settings--frame-groups'."
  (insert (propertize (concat (lispm-desktop-settings--heading-indent) title)
                      'face 'bold 'lispm-desktop-settings-group title)
          "\n"))

(defconst lispm-desktop-settings--group-margin 12
  "Pixels between a group box and the pane's sides.")

(defun lispm-desktop-settings--frame-groups ()
  "Frame each group of settings in the current buffer in a group box, as
Mac OS 9's control panels framed theirs: its heading becomes the box's
titled top edge, each of its lines gets the box's sides, as tall as the
line, and its bottom edge closes it, a gap after it."
  (let* ((window (get-buffer-window (current-buffer) t))
         (width (if window (window-body-width window t) 500))
         (tty (lispm-desktop-tty-p))
         ;; A text terminal keeps the window's last column for its sign of
         ;; a long line.
         (width (- width (if tty 2 0)))
         (margin (lispm-desktop-px lispm-desktop-settings--group-margin))
         (outside (propertize " " 'display `(space :width (,margin))))
         (box (- width (* 2 margin)))
         (headings nil))
    (goto-char (point-min))
    (while (not (eobp))
      (when-let* ((title (get-text-property (point) 'lispm-desktop-settings-group)))
        (push (cons (point) title) headings))
      (forward-line 1))
    ;; From the last group up, so earlier places hold.
    (let ((end (point-max)))
      (pcase-dolist (`(,start . ,title) headings)
        (save-excursion
          (goto-char end)
          (insert outside (lispm-ui-group-edge box nil t) "\n"
                  (if tty "" (concat (propertize " " 'display '(space :height (8))) "\n")))
          (goto-char start)
          (forward-line 1)
          (while (< (point) end)
            (let* ((height (if window
                               ;; The newline counted in, so a blank line
                               ;; measures as tall as it shows.
                               (max 1 (cdr (window-text-pixel-size window (line-beginning-position)
                                                                   (min (1+ (line-end-position))
                                                                        (point-max)))))
                             16))
                   (left (concat outside (lispm-ui-group-side height)))
                   (right (concat (propertize " " 'display
                                              (if tty
                                                  `(space :align-to ,(+ margin box -1))
                                                `(space :align-to (- right (,(+ margin 2))))))
                                  (lispm-ui-group-side height))))
              (put-text-property (line-beginning-position) (min (1+ (line-end-position)) (point-max))
                                 'line-prefix left)
              (end-of-line)
              ;; On a blank line the side is the line's first text, so it
              ;; carries the line's prefix too.
              (insert (propertize right 'line-prefix left))
              (setq end (+ end (length right)))
              (forward-line 1)))
          (goto-char start)
          (delete-region start (line-end-position))
          (insert outside (propertize (lispm-ui-group-edge box title)
                                      'lispm-ui-label title)))
        (setq end start)))))

(defun lispm-desktop-settings--note (text)
  "Insert TEXT, a remark about the settings above, dimmed."
  (insert (lispm-desktop-settings--indent) (propertize text 'face 'shadow) "\n"))

(defun lispm-desktop-settings--text-width (indent)
  "Return the pixels a line of the pane has for text after INDENT pixels,
inside its group box."
  (let ((window (get-buffer-window (current-buffer) t)))
    (- (if window (window-body-width window t) 500)
       indent (* 4 (lispm-desktop-px lispm-desktop-settings--group-margin)))))

(defun lispm-desktop-settings--wrap (text width)
  "Return TEXT broken between words, or the characters of Chinese and
Japanese, into lines at most WIDTH pixels wide when dimmed; a word wider
than that stands alone, cut short."
  (mapcar (lambda (line)
            (let ((wide (lispm-ui-text-width line 'shadow)))
              (if (<= wide width)
                  line
                (lispm-desktop-settings--truncate
                 line (max 2 (1- (/ (* (length line) width) wide)))))))
          (lispm-ui-text-wrap
           text (lambda (line) (<= (lispm-ui-text-width line 'shadow) width)))))

(defun lispm-desktop-settings--paragraph (text &optional indent)
  "Insert TEXT, a remark about the settings above, dimmed and wrapped to
the pane.  INDENT, a string, comes before each line instead of the
indent of a row of settings."
  (let ((indent (or indent (lispm-desktop-settings--indent))))
    (dolist (line (lispm-desktop-settings--wrap
                   text (lispm-desktop-settings--text-width (string-pixel-width indent))))
      (insert indent (propertize line 'face 'shadow) "\n"))))

(defun lispm-desktop-settings--save (variable value)
  "Set VARIABLE to VALUE now and for every later start."
  (let ((inhibit-message t)
        (save-silently t))
    (customize-save-variable variable value)))

;;;; Panels

(defun lispm-desktop-settings--sample-window (palette width title button)
  "Draw an appearance sample using PALETTE at WIDTH, with TITLE and BUTTON.
Use the actual window and control renderers, without changing the desktop."
  (let* ((svg (svg-create width 144))
         (inside (- width 44))
         (button-width (min (- inside 16) (max 80 (lispm-ui-push-button-width button))))
         (ink (plist-get palette :outline)))
    (lispm-ui-svg-paint svg 0 0 width 144 (plist-get palette :desktop))
    (lispm-ui-svg-outline svg 0 0 width 144 ink)
    (lispm-ui-svg-paint svg 21 12 (+ inside 2) 120 ink)
    (lispm-ui-svg-paint svg 22 13 inside 118 (plist-get palette :chrome))
    (lispm-ui-svg-embed svg (lispm-ui-draw-title-bar palette inside title t)
                        22 13 inside lispm-ui-title-bar-height)
    (lispm-ui-svg-paint svg 22 34 inside 62 (plist-get palette :content))
    (cl-loop for name in '("notes.org" "palette.el" "readme.md")
             for row from 0
             for y = (+ 35 (* row 20))
             for selected = (= row 1)
             do (when selected
                  (lispm-ui-svg-paint svg 22 y inside 20 (plist-get palette :highlight)))
             (lispm-ui-svg-content svg name 32 y 20
                                   (plist-get palette (if selected :highlight-text :text))
                                   'lispm-ui-list))
    (lispm-ui-svg-paint svg 22 96 inside 1 ink)
    (lispm-ui-svg-push-button svg (- width button-width 30) 104 palette button button-width)
    svg))

(defun lispm-desktop-settings--appearance-preview ()
  "Show a read-only sample when the visible panel has room for it."
  (when-let* ((window (get-buffer-window (current-buffer) t))
              ((display-images-p (window-frame window)))
              ((image-type-available-p 'svg))
              (width (min 440 (lispm-desktop-settings--text-width 28)))
              ((>= width 240))
              (room (- (window-body-height window t)
                       (cdr (window-text-pixel-size window (point-min) (point-max)))))
              ((>= room 194)))
    (let ((title (or (lispm-desktop-theme-get :label) (symbol-name lispm-desktop-theme)))
          (label (lispm-desktop-tr "Open")))
      (lispm-desktop-settings--heading (lispm-desktop-tr "Preview"))
      (insert (propertize " " 'display `(space :align-to (- center (,(/ width 2))))))
      (insert-image (lispm-ui-look-sized-image
                     (list 'appearance-preview title label width)
                     (lambda ()
                       (lispm-desktop-settings--sample-window
                        lispm-ui-current-palette width title label))))
      (insert "\n")
      ;; Keep the preview visible at its original minimum panel height.
      (when (>= room (+ 194 10))
        (insert (propertize " " 'display '(space :height (10)))
                (propertize "\n" 'line-height t))))))

(defun lispm-desktop-settings--theme-choice (entry)
  "Return the theme key, label, measured width and translated note for ENTRY."
  (pcase-let* ((`(,theme . ,props) entry)
               (label (or (plist-get props :label) (symbol-name theme)))
               (note (plist-get props :note)))
    (list theme label (lispm-ui-text-width label 'default)
          (and note (lispm-desktop-tr note)))))

(defun lispm-desktop-settings--theme-note-column (choices room)
  "Return the offset from the labels to the notes for CHOICES within ROOM.
If any translated note would overflow, return nil to stack all notes."
  (let ((column (+ (lispm-desktop-px 12)
                   (or (cl-loop for (_ _ width) in choices maximize width) 0))))
    (when (cl-loop for (_ _ _ note) in choices
                   always (or (null note)
                              (<= (+ column (lispm-ui-text-width note 'shadow)) room)))
      column)))

(defun lispm-desktop-settings--themes ()
  "Insert the Themes panel with the choices from `lispm-desktop-themes'."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Theme"))
  (let* ((choices (mapcar #'lispm-desktop-settings--theme-choice lispm-desktop-themes))
         (indent (lispm-desktop-settings--under-label 'radio))
         (room (lispm-desktop-settings--text-width (string-pixel-width indent)))
         (column (lispm-desktop-settings--theme-note-column choices room)))
    (pcase-dolist (`(,theme ,label ,width ,note) choices)
      (lispm-desktop-settings--radio
       label (eq lispm-desktop-theme theme)
       (lambda () (lispm-desktop-set-theme theme))
       (and column note) (and column (lispm-ui-text-space (- column width))))
      (when (and note (null column))
        (lispm-desktop-settings--paragraph note indent))))
  (insert "\n")
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "The menu bar, the title bars and the lists take their colours from the theme."))
  (lispm-desktop-settings--appearance-preview))

(defun lispm-desktop-settings--swatch (color)
  "Return a swatch of COLOR, one icon wide, or two cells of it on a text
terminal."
  (if (lispm-desktop-tty-p)
      (propertize "██" 'face `(:foreground ,color))
   (propertize " " 'display (lispm-ui-image
                            (list 'swatch color)
                            (lambda ()
                              (let ((svg (svg-create 28 14)))
                                (svg-rectangle svg 0.5 0.5 27 13 :fill color
                                               :stroke (lispm-ui-color :text))
                                svg))))))

(defun lispm-desktop-settings--choose-color ()
  "Ask for the desktop's colour and keep it, written #RRGGBB.
`read-color' returns a colour typed by name as #RRRRGGGGBBBB, which the
desktop's SVG cannot read."
  (let ((color (lispm-desktop--hex-color (read-color (lispm-desktop-tr "Desktop colour: ") t))))
    (when color
      (lispm-desktop-settings--save 'lispm-desktop-color color))))

(declare-function lispm-desktop-picture-file-p "lispm-desktop-surface" (&optional file))

(defun lispm-desktop-settings--picture-preview ()
  "Insert a small view of the desktop picture."
  (when-let* ((file (lispm-desktop-picture-file-p))
              ((display-images-p)))
    (insert (lispm-desktop-settings--indent))
    (insert-image (create-image file nil nil :max-width 160 :max-height 100 :ascent 'center))
    (insert "\n")))

(defun lispm-desktop-settings--desktop ()
  "Insert the Desktop panel: its colour, its picture, its icons."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Colour"))
  (lispm-desktop-settings--radio (lispm-desktop-tr "From the theme") (null lispm-desktop-color)
                                 (lambda () (lispm-desktop-settings--save 'lispm-desktop-color nil)))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--radio-button (lispm-desktop-tr "Your own") (and lispm-desktop-color t)
                                        #'lispm-desktop-settings--choose-color
                                        (lispm-desktop-tr "Choose a colour"))
  (insert " " (lispm-desktop-settings--swatch (lispm-desktop--color)) " ")
  (lispm-desktop-settings--button (lispm-desktop-tr "Choose…") #'lispm-desktop-settings--choose-color
                                  (lispm-desktop-tr "Choose the desktop's colour"))
  (insert "\n")
  (lispm-desktop-settings--heading (lispm-desktop-tr "Picture"))
  (lispm-desktop-settings--picture-preview)
  (lispm-desktop-settings--note (if (lispm-desktop-picture-file-p)
                                    (abbreviate-file-name lispm-desktop-picture)
                                  (lispm-desktop-tr "None: the desktop shows its colour.")))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Choose…")
                                  (lambda () (call-interactively #'lispm-desktop-choose-picture))
                                  (lispm-desktop-tr "Choose a picture for the desktop"))
  (insert " ")
  (when (lispm-desktop-picture-file-p)
    (lispm-desktop-settings--button (lispm-desktop-tr "None") #'lispm-desktop-remove-picture
                                    (lispm-desktop-tr "Show the desktop's colour alone")))
  (insert "\n\n")
  (pcase-dolist (`(,position ,label ,note)
                 `((fill ,(lispm-desktop-tr "Fill") ,(lispm-desktop-tr "cropped to the desktop"))
                   (fit ,(lispm-desktop-tr "Fit") ,(lispm-desktop-tr "whole, the colour around"))
                   (center ,(lispm-desktop-tr "Center") ,(lispm-desktop-tr "at its own size"))
                   (tile ,(lispm-desktop-tr "Tile") ,(lispm-desktop-tr "repeated"))))
    (lispm-desktop-settings--radio label (eq lispm-desktop-picture-position position)
                                   (lambda () (lispm-desktop-settings--save 'lispm-desktop-picture-position position))
                                   note))
  (lispm-desktop-settings--heading (lispm-desktop-tr "Icons"))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Arrange Icons") #'lispm-desktop-arrange-icons
                                  (lispm-desktop-tr "Put the desktop's icons back where they stood at first"))
  (insert "\n")
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "Dragged icons land on the grid; this puts every one back.")))

(defun lispm-desktop-settings--keyboard ()
  "Insert the Keyboard panel: Vim or Emacs keys."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Editing"))
  (lispm-desktop-settings--radio (lispm-desktop-tr "Vim keys") (eq lispm-desktop-editing-style 'vim)
                                 (lambda () (lispm-desktop-settings--save 'lispm-desktop-editing-style 'vim))
                                 (lispm-desktop-tr "Evil in files; Emacs keys elsewhere"))
  (lispm-desktop-settings--radio (lispm-desktop-tr "Emacs keys") (eq lispm-desktop-editing-style 'emacs)
                                 (lambda () (lispm-desktop-settings--save 'lispm-desktop-editing-style 'emacs)))
  (insert "\n")
  (lispm-desktop-settings--note (lispm-desktop-tr "Takes effect at the next start."))
  (when (eq system-type 'darwin)
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr "Command is Meta: Command-C and Command-V copy and paste."))))

(defun lispm-desktop-settings--language ()
  "Insert the Language panel: the language LispM speaks, the computer's
or one of its own, each named in itself, and in the language spoken."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Language"))
  (lispm-desktop-settings--radio (lispm-desktop-tr "The computer's language") (null lispm-desktop-language)
                                 (lambda () (lispm-desktop-set-language nil))
                                 (lispm-desktop-language-name (lispm-desktop-system-language)))
  (pcase-dolist (`(,language ,english) lispm-desktop-languages)
    (let ((name (lispm-desktop-language-name language))
          (translated (lispm-desktop-tr english)))
      (lispm-desktop-settings--radio name (eq lispm-desktop-language language)
                                     (lambda () (lispm-desktop-set-language language))
                                     (unless (equal translated name) translated))))
  (insert "\n")
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "Menus, windows and messages change at once. Documents, web pages, and what programs and agents say keep their own language.")))

(defun lispm-desktop-settings--change (variable prompt)
  "Ask with PROMPT for a new value of the string VARIABLE, and keep it."
  (let ((value (string-trim (read-string prompt (symbol-value variable)))))
    (unless (string-empty-p value)
      (lispm-desktop-settings--save variable value))))

(defun lispm-desktop-settings--browser ()
  "Insert the Browser panel: home page, search, history and bookmarks."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Home Page"))
  (lispm-desktop-settings--note lispm-browser-home-url)
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Change…")
                                  (lambda () (lispm-desktop-settings--change 'lispm-browser-home-url
                                                                             (lispm-desktop-tr "Home page: ")))
                                  (lispm-desktop-tr "Change the page Home goes to"))
  (insert "\n")
  (lispm-desktop-settings--heading (lispm-desktop-tr "Search"))
  (lispm-desktop-settings--note lispm-browser-search-url)
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Change…")
                                  (lambda () (lispm-desktop-settings--change
                                              'lispm-browser-search-url
                                              (lispm-desktop-tr "Search address (%s for the words): ")))
                                  (lispm-desktop-tr "Change where what is typed in the location field is searched"))
  (insert "\n")
  (lispm-desktop-settings--heading (lispm-desktop-tr "History"))
  (let ((visited (length (lispm-browser-history))))
    (lispm-desktop-settings--paragraph
     (lispm-desktop-tr-n "%d page visited is kept, of at most %d." "%d pages visited are kept, of at most %d."
                         visited visited lispm-browser-history-size)))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Clear History…") #'lispm-browser-clear-history
                                  (lispm-desktop-tr "Forget every page visited"))
  (insert "\n")
  (lispm-desktop-settings--heading (lispm-desktop-tr "Bookmarks"))
  (lispm-desktop-settings--note (lispm-desktop-tr-n "%d bookmark." "%d bookmarks." (length (lispm-browser-bookmarks))))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Edit Bookmarks…") #'lispm-desktop-browser-edit-bookmarks
                                  (lispm-desktop-tr "List the bookmarks in the browser"))
  (insert "\n"))

(defun lispm-desktop-settings--proxy-server ()
  "Ask for the proxy's address, HOST:PORT, and keep it; return non-nil
when one is kept."
  (let ((server (string-trim (read-string (lispm-desktop-tr "Proxy server (host:port): ") lispm-desktop-proxy-server))))
    (cond ((string-empty-p server) nil)
          ((lispm-desktop-proxy-parse-server server)
           (lispm-desktop-settings--save 'lispm-desktop-proxy-server server)
           t)
          (t (user-error (lispm-desktop-tr "Write the proxy server as host:port, as 127.0.0.1:7890"))))))

(defun lispm-desktop-settings--proxy-type (type)
  "Send LispM's connections through a proxy of TYPE, `http' or `socks5', or
through none when TYPE is nil.  The proxy's address is asked for when
none is known yet."
  (when (or (null type)
            (lispm-desktop-proxy-parse-server lispm-desktop-proxy-server)
            (lispm-desktop-settings--proxy-server))
    (lispm-desktop-settings--save 'lispm-desktop-proxy-type type)))

(defun lispm-desktop-settings--proxy-exceptions ()
  "Ask for the hosts reached directly, not through the proxy, and keep them."
  (lispm-desktop-settings--save
   'lispm-desktop-proxy-exceptions
   (split-string (read-string (lispm-desktop-tr "Hosts reached directly (separated by commas): ")
                              (string-join lispm-desktop-proxy-exceptions ", "))
                 "[, ]+" t)))

(defun lispm-desktop-settings--network ()
  "Insert the Network panel: the proxy, none, HTTP or SOCKS5, its address,
and the hosts reached directly."
  (lispm-desktop-settings--heading (lispm-desktop-tr "Proxy"))
  (pcase-dolist (`(,type ,label ,note) `((nil ,(lispm-desktop-tr "None") ,(lispm-desktop-tr "the system's own, if any"))
                                         (http "HTTP" ,(lispm-desktop-tr "HTTPS goes through it too"))
                                         (socks5 "SOCKS5" ,(lispm-desktop-tr "it looks the names up too"))))
    (lispm-desktop-settings--radio label (eq lispm-desktop-proxy-type type)
                                   (lambda () (lispm-desktop-settings--proxy-type type))
                                   note))
  (insert "\n")
  (lispm-desktop-settings--note (if lispm-desktop-proxy-server
                                    (lispm-desktop-tr "Server: %s" lispm-desktop-proxy-server)
                                  (lispm-desktop-tr "No server yet.")))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Change…") #'lispm-desktop-settings--proxy-server
                                  (lispm-desktop-tr "Change the proxy's address, host:port"))
  (insert "\n\n")
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "Emacs, the browser's pages and the programs Emacs starts all connect through it."))
  (when (and lispm-desktop-proxy-type (lispm-desktop-settings--browser-p)
             (fboundp 'lispm-browser-proxy-followed-p)
             (not (lispm-browser-proxy-followed-p)))
    (lispm-desktop-settings--paragraph (lispm-desktop-tr "The browser's pages follow once its module is built.")))
  (lispm-desktop-settings--heading (lispm-desktop-tr "Direct Connections"))
  (lispm-desktop-settings--note
   (if lispm-desktop-proxy-exceptions
       (lispm-desktop-settings--truncate (string-join lispm-desktop-proxy-exceptions ", ") 58)
     (lispm-desktop-tr "None but this computer's own addresses.")))
  (insert (lispm-desktop-settings--indent))
  (lispm-desktop-settings--button (lispm-desktop-tr "Change…") #'lispm-desktop-settings--proxy-exceptions
                                  (lispm-desktop-tr "Change the hosts reached directly, not through the proxy"))
  (insert "\n\n")
  (lispm-desktop-settings--paragraph
   (lispm-desktop-tr "Hosts reached directly, not through the proxy, and their subdomains; this computer's own addresses always are.")))

(defun lispm-desktop-settings--fit (text width)
  "Return TEXT as it fits in WIDTH pixels when dimmed: whole, or its first
words and an ellipsis."
  (if (<= (lispm-ui-text-width text 'shadow) width)
      text
    (concat (car (lispm-desktop-settings--wrap text (max 20 (- width (lispm-desktop-px 12))))) "…")))

(defun lispm-desktop-settings--note-room (label)
  "Return the pixels left for a note after a radio button or check box
named LABEL in a row of settings."
  (- (lispm-desktop-settings--text-width (lispm-desktop-px 48))
     (lispm-ui-text-width label 'default)))

(provide 'lispm-desktop-settings-preferences)
;;; lispm-desktop-settings-preferences.el ends here
