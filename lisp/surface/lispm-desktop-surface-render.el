;;; lispm-desktop-surface-render.el --- Render for Surface  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-surface.el.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'seq)
(require 'subr-x)
(require 'lispm-desktop-core)
(require 'lispm-desktop-look)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-tty-images)

(defvar lispm-desktop-buffer-name)
(declare-function lispm-desktop--browser-p "lispm-desktop-surface" ())
(defvar lispm-desktop-items)
(declare-function lispm-desktop--item-label "lispm-desktop-surface" (spec))
(declare-function lispm-desktop--item-help "lispm-desktop-surface" (spec))
(defvar lispm-desktop-icon-size)
(defvar lispm-desktop-column)
(defvar lispm-desktop-margin)
(defvar lispm-desktop-gap)
(defvar lispm-desktop--trash-full)
(defvar lispm-desktop-color)
(defvar lispm-desktop-picture)
(defvar lispm-desktop-picture-position)
(defvar lispm-desktop-icon-places)
(defvar lispm-desktop-aliases)
(declare-function lispm-desktop-picture-file-p "lispm-desktop-surface" (&optional file))
(defvar lispm-desktop-genera--welcome-cursor-xy)
(defvar lispm-desktop--background)
(defvar lispm-desktop--drawn-coach-mark)
(declare-function lispm-desktop-buffer "lispm-desktop-surface" ())
(declare-function lispm-desktop-genera-insert-canvas "lispm-desktop-genera"
                  (image width height &optional cursor-xy native))
(declare-function lispm-desktop-genera--native-root-p "lispm-desktop-genera" (&optional window))
(declare-function lispm-desktop-genera-root-text "lispm-desktop-genera"
                  (width height &optional logo))
(declare-function lispm-desktop-genera--welcome-logo "lispm-desktop-genera" (win))

(defun lispm-desktop--hex-color (color)
  "Return COLOR, any colour Emacs takes, written #RRGGBB, or nil if it is none.
SVG takes #RRGGBB, but not all Emacs takes: the #RRRRGGGGBBBB `read-color'
returns, rgb:R/G/B, or names such as \"dark slate blue\" and \"gray50\", which
SVG paints black.  A colour written in hex is read as written; a name is
resolved by a graphic display, else by the table of X's colour names, as a
text terminal shows names only roughly."
  (when-let* (((stringp color))
              (values (or (color-values-from-color-spec color)
                          (and (display-graphic-p) (color-values color))
                          (cdr (assoc (tty-color-canonicalize color) color-name-rgb-alist)))))
    (apply #'color-rgb-to-hex
           (append (mapcar (lambda (value) (/ value 65535.0)) values) '(2)))))

(defun lispm-desktop--color ()
  "Return the desktop's colour, written #RRGGBB as SVG takes it:
`lispm-desktop-color', or the theme's when that is unset or no colour."
  (or (lispm-desktop--hex-color lispm-desktop-color)
      (lispm-desktop--hex-color (lispm-ui-color :desktop))
      "#666699"))

(defun lispm-desktop--darken (svg)
  "Return SVG with every colour halved, as Mac OS 9 darkened a selected icon."
  (replace-regexp-in-string
   "#\\([[:xdigit:]]\\{6\\}\\)"
   (lambda (match)
     (apply #'format "#%02X%02X%02X"
            (mapcar (lambda (i) (/ (string-to-number (substring match i (+ i 2)) 16) 2))
                    '(1 3 5))))
   svg t t))

(defvar lispm-desktop--svg-icons (make-hash-table :test #'equal)
  "Icons ready to nest, by (FILE . SELECTED): (ROOT-ATTRIBUTES . CONTENT).
Kept by file, as another look draws an icon of the same name from
another.")

(defun lispm-desktop--icon-parts (name selected)
  "Return icon NAME, darkened when SELECTED, ready to nest in the desktop.
The value is (ATTRIBUTES . CONTENT): what its root element declares that
its content needs (its view box, namespaces, rendering) and the content."
  (let ((file (lispm-ui-icon-file name)))
    (if (not (and (stringp file) (file-readable-p file)))
        (cons "viewBox=\"0 0 32 32\"" "")
      (or (gethash (cons file selected) lispm-desktop--svg-icons)
          (puthash
           (cons file selected)
           (let* ((text (with-temp-buffer
                          (insert-file-contents file)
                          (buffer-string)))
                  (text (if selected (lispm-desktop--darken text) text))
                  (start (string-match "<svg\\b[^>]*>" text))
                  (root (match-string 0 text))
                  (end (string-match "</svg>[ \t\r\n]*\\'" text))
                  (box (if (string-match "viewBox=\"\\([^\"]*\\)\"" root)
                           (match-string 1 root)
                         (format "0 0 %s %s"
                                 (if (string-match "width=\"\\([0-9.]+\\)" root) (match-string 1 root) 32)
                                 (if (string-match "height=\"\\([0-9.]+\\)" root) (match-string 1 root) 32)))))
             (cons (concat (format "viewBox=\"%s\"" box)
                           (let ((pos 0) (kept ""))
                             (while (string-match "\\(xmlns:[A-Za-z]+\\|shape-rendering\\)=\"[^\"]*\"" root pos)
                               (setq kept (concat kept " " (match-string 0 root))
                                     pos (match-end 0)))
                             kept))
                   (substring text (+ start (length root)) end)))
           lispm-desktop--svg-icons)))))

(defun lispm-desktop--nest (name selected x y &optional size)
  "Return icon NAME, darkened when SELECTED, as SVG standing at X, Y.
SIZE defaults to `lispm-desktop-icon-size'."
  (let ((s (or size lispm-desktop-icon-size)))
    (pcase-let ((`(,attributes . ,content) (lispm-desktop--icon-parts name selected)))
      (format "<svg x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" %s>%s</svg>"
              x y s s attributes content))))

(defvar-local lispm-desktop--selected nil
  "Key of the selected desktop icon, or nil.")

(defvar-local lispm-desktop--hits nil
  "Where each icon and its name were drawn: (KEY LEFT TOP RIGHT BOTTOM).")

(defun lispm-desktop--alias-app-p (app)
  "Return non-nil when APP, a key of `lispm-desktop-apps', is an application
an alias can stand for: one that opens, with a large icon to draw the
alias with, as the Applications folder lists one, see
`lispm-desktop-apps-large-icon'.  Whether it shows in the Application
menu, its :visible, does not matter: the LispM Guide is listed there only
while it is open."
  (and (functionp (plist-get (alist-get app lispm-desktop-apps) :activate))
       (lispm-desktop-apps-large-icon app)))

(defun lispm-desktop--alias-items ()
  "Return the aliases standing on the desktop, as `lispm-desktop-items'
holds icons: those of `lispm-desktop-aliases' whose application is one,
see `lispm-desktop--alias-app-p', no icon of the desktop's own standing
for it."
  (seq-keep (lambda (app)
              (when-let* (((not (assq app lispm-desktop-items)))
                          ((lispm-desktop--alias-app-p app))
                          (icon (lispm-desktop-apps-large-icon app)))
                (list app :alias app :icon icon
                      :command (lambda () (interactive) (lispm-desktop-apps-activate app)))))
            lispm-desktop-aliases))

(defun lispm-desktop--items ()
  "Return the desktop's icons that show, see `lispm-desktop-items', the
aliases after its own, the Trash last."
  (let ((items (seq-filter (lambda (item)
                             (let ((visible (plist-get (cdr item) :visible)))
                               (or (not visible) (save-current-buffer (funcall visible)))))
                           lispm-desktop-items)))
    (append (seq-remove (lambda (item) (plist-get (cdr item) :bottom)) items)
            (lispm-desktop--alias-items)
            (seq-filter (lambda (item) (plist-get (cdr item) :bottom)) items))))

(defun lispm-desktop--item (key)
  "Return the properties of the desktop icon KEY that shows, or nil."
  (cdr (assq key (lispm-desktop--items))))

(defun lispm-desktop--item-icon (spec)
  "Return the icon of the desktop item whose properties are SPEC."
  (if-let* ((function (plist-get spec :icon-function)))
      (save-current-buffer (funcall function))
    (plist-get spec :icon)))

(defun lispm-desktop-entry-items (&optional include-trash)
  "Return menu items for the desktop's visible entrypoints, `lispm-desktop-items'
and `lispm-desktop-aliases'; omit bottom items such as Trash unless
INCLUDE-TRASH is non-nil."
  (seq-keep (lambda (item)
              (when (or include-trash (not (plist-get (cdr item) :bottom)))
                (list :label (lispm-desktop--item-label (cdr item))
                      :action (plist-get (cdr item) :command)
                      :key-id (car item))))
            (lispm-desktop--items)))

(defun lispm-desktop--escape (text)
  "Return TEXT escaped for SVG."
  (replace-regexp-in-string
   "[&<>\"]" (lambda (char) (pcase char ("&" "&amp;") ("<" "&lt;") (">" "&gt;") (_ "&quot;")))
   text t t))

(defun lispm-desktop--font ()
  "Return the names' font as (FAMILY SIZE ASCENT), sizes in pixels."
  (let* ((font (ignore-errors (face-font 'lispm-ui-list)))
         (info (and font (ignore-errors (font-info font))))
         (family (face-attribute 'lispm-ui-list :family nil t)))
    (list (if (stringp family) family "Geneva")
          (if info (aref info 2) 12)
          (if info (aref info 8) 10))))

(defvar lispm-desktop--picture-sizes (make-hash-table :test #'equal)
  "Sizes of pictures by file and modification time: (WIDTH . HEIGHT).")

(defun lispm-desktop--picture-size (file)
  "Return the size in pixels of picture FILE, as (WIDTH . HEIGHT)."
  (let ((key (cons file (file-attribute-modification-time (file-attributes file)))))
    (or (gethash key lispm-desktop--picture-sizes)
        (puthash key (or (ignore-errors (image-size (create-image file nil nil :scale 1) t))
                         '(256 . 256))
                 lispm-desktop--picture-sizes))))

;; A picture is drawn by the SVG renderer, which reads the whole file each
;; time the desktop is drawn: a photograph many times the desktop's size
;; makes every click slow, and a drag slower still.  So the desktop is
;; drawn from a copy scaled to it, made once in the background by the
;; system's own tool (sips on macOS, ImageMagick elsewhere); until it is
;; made, and where no tool is found, the picture itself is drawn.

(defvar lispm-desktop--scaled nil
  "The picture's copy scaled to the desktop: (FILE TIME WIDTH HEIGHT COPY).")

(defvar lispm-desktop--scaling nil
  "Non-nil while the picture is being scaled in the background.")

(defun lispm-desktop--scale-command (file copy width height)
  "Return the command scaling picture FILE to WIDTH by HEIGHT pixels into
COPY, or nil when no tool for it is installed."
  (let ((size (format "%dx%d!" width height)))
    (cond ((executable-find "sips")
           (list "sips" "-s" "format" "jpeg" "-s" "formatOptions" "90"
                 "-z" (number-to-string height) (number-to-string width) file "--out" copy))
          ((executable-find "magick") (list "magick" file "-resize" size "-quality" "90" copy))
          ((and (not (lispm-desktop-windows-p)) (executable-find "convert"))
           (list "convert" file "-resize" size "-quality" "90" copy)))))

(defun lispm-desktop--scale-picture (file time width height)
  "Start scaling picture FILE of modification TIME to WIDTH by HEIGHT pixels,
in the background; the desktop is drawn again from the copy once made."
  (let* ((directory (file-name-as-directory (locate-user-emacs-file "lispm-desktop-surface")))
         (copy (expand-file-name (format "picture-%s.jpg"
                                         (md5 (format "%s %S %d %d" file time width height)))
                                 directory))
         (command (lispm-desktop--scale-command file copy width height)))
    (when (and command (not lispm-desktop--scaling))
      (make-directory directory t)
      (setq lispm-desktop--scaling t)
      (lispm-exec
       (car command) (cdr command)
       (lambda (exit _output _errors)
         (setq lispm-desktop--scaling nil)
         (when (and (eql exit 0) (file-readable-p copy))
           ;; Only the copy now drawn is kept.
           (dolist (old (directory-files directory t "\\`picture-.*\\.jpg\\'"))
             (unless (equal old copy)
               (ignore-errors (delete-file old))))
           (setq lispm-desktop--scaled (list file time width height copy))
           (when (get-buffer lispm-desktop-buffer-name)
             (lispm-desktop--render))))))))

(defvar lispm-desktop--picture-position nil
  "How the picture being drawn covers the desktop, while it is not placed
by `lispm-desktop-picture-position', as a look's own picture is not.
Bound rather than that setting, whose watcher draws the desktop again.")

(defun lispm-desktop--picture-in-use ()
  "Return the picture covering the desktop as (FILE . POSITION), or nil:
`lispm-desktop-picture' as `lispm-desktop-picture-position' places it,
else the look's own :picture filling the desktop, see
`lispm-ui-look-define'."
  (cond ((when-let* ((file (lispm-desktop-picture-file-p)))
           (cons file lispm-desktop-picture-position)))
        ((when-let* ((own (lispm-ui-look-get :picture))
                     (file (lispm-desktop-picture-file-p
                            (expand-file-name own lispm-desktop-directory))))
           (cons file 'fill)))))

(defun lispm-desktop--picture-file (width height &optional file)
  "Return the picture file to draw a WIDTH by HEIGHT desktop from: a copy of
picture FILE, by default `lispm-desktop-picture', scaled to it, when
made, else the picture itself.  Only a picture filling the desktop or
fitted to it is scaled, to the display's pixels; a copy too small is
made again, larger."
  (let* ((file (or file (lispm-desktop-picture-file-p)))
         (time (file-attribute-modification-time (file-attributes file))))
    (pcase-let* ((`(,picture-width . ,picture-height) (lispm-desktop--picture-size file))
                 (density (if (fboundp 'frame-scale-factor) (frame-scale-factor) 1))
                 (position (or lispm-desktop--picture-position lispm-desktop-picture-position))
                 (factor (* density (funcall (if (eq position 'fit) #'min #'max)
                                             (/ width (float picture-width))
                                             (/ height (float picture-height)))))
                 (wanted-width (ceiling (* picture-width factor)))
                 (wanted-height (ceiling (* picture-height factor))))
      (cond ((or (not (memq position '(fill fit)))
                 (>= factor 0.9))
             file)
            ((pcase lispm-desktop--scaled
               (`(,(pred (equal file)) ,(pred (equal time)) ,copy-width ,copy-height ,copy)
                (and (>= copy-width wanted-width) (>= copy-height wanted-height)
                     (file-readable-p copy) copy))))
            (t (lispm-desktop--scale-picture file time wanted-width wanted-height)
               file)))))

(defun lispm-desktop--picture (width height &optional file)
  "Return the SVG laying a picture over WIDTH by HEIGHT, or nil: FILE, by
default `lispm-desktop-picture'.  The picture is named relative to its own
folder, the desktop image's base."
  (when-let* ((file (lispm-desktop-picture-file-p file)))
    (let ((href (lispm-desktop--escape (url-hexify-string (file-name-nondirectory file)))))
      (pcase (or lispm-desktop--picture-position lispm-desktop-picture-position)
        ('center
         (pcase-let ((`(,w . ,h) (lispm-desktop--picture-size file)))
           (format "<image href=\"%s\" xlink:href=\"%s\" x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\"/>"
                   href href (/ (- width w) 2) (/ (- height h) 2) w h)))
        ('tile
         (pcase-let ((`(,w . ,h) (lispm-desktop--picture-size file)))
           (concat (format "<defs><pattern id=\"lispm-desktop-tile\" width=\"%d\" height=\"%d\" patternUnits=\"userSpaceOnUse\">" w h)
                   (format "<image href=\"%s\" xlink:href=\"%s\" width=\"%d\" height=\"%d\"/>" href href w h)
                   "</pattern></defs>"
                   (format "<rect width=\"%d\" height=\"%d\" fill=\"url(#lispm-desktop-tile)\"/>" width height))))
        (position
         (format "<image href=\"%s\" xlink:href=\"%s\" width=\"%d\" height=\"%d\" preserveAspectRatio=\"xMidYMid %s\"/>"
                 href href width height (if (eq position 'fit) "meet" "slice")))))))

(defvar-local lispm-desktop--image nil
  "The desktop's image as last drawn.")

(defun lispm-desktop--cell-size ()
  "Return the size of an icon's cell, its name included: (WIDTH . HEIGHT)."
  (pcase-let ((`(,_ ,size ,_) (lispm-desktop--font)))
    (cons lispm-desktop-column (+ lispm-desktop-icon-size 4 size 4))))

(defun lispm-desktop--place-xy (place width height)
  "Return where PLACE puts a cell on a desktop WIDTH by HEIGHT: (X . Y),
its top left corner, kept whole on the desktop."
  (pcase-let ((`(,cell-width . ,cell-height) (lispm-desktop--cell-size)))
    (cons (max 0 (min (- width cell-width)
                      (if-let* ((right (plist-get place :right)))
                          (- width right cell-width)
                        (or (plist-get place :left) 0))))
          (max 0 (min (- height cell-height)
                      (if-let* ((bottom (plist-get place :bottom)))
                          (- height bottom cell-height)
                        (or (plist-get place :top) 0)))))))

(defun lispm-desktop--xy-place (x y width height)
  "Return the place of a cell at X, Y on a desktop WIDTH by HEIGHT, measured
from the edges nearest it."
  (pcase-let ((`(,cell-width . ,cell-height) (lispm-desktop--cell-size)))
    (append (if (> (+ x (/ cell-width 2)) (/ width 2))
                (list :right (- width x cell-width))
              (list :left x))
            (if (> (+ y (/ cell-height 2)) (/ height 2))
                (list :bottom (- height y cell-height))
              (list :top y)))))

(defun lispm-desktop--rows (height)
  "Return how many cells a column holds on a desktop HEIGHT pixels high,
between its margins: at least one."
  (pcase-let ((`(,_ . ,cell-height) (lispm-desktop--cell-size)))
    (max 1 (/ (+ (- height (* 2 lispm-desktop-margin)) lispm-desktop-gap)
              (+ cell-height lispm-desktop-gap)))))

(cl-defgeneric lispm-desktop-icon-side ()
  "Return the horizontal edge unplaced desktop icons line up along:
`:right' on Mac OS 9, `:left' on PC, or nil when the look has no desktop
icons (as on Symbolics Open Genera).
Configured by `:icon-side' in `lispm-ui-look-define' (by default `:right')."
  (lispm-desktop-look-property :icon-side :right))

(defun lispm-desktop--label-text (item)
  "Return the translated name of ITEM in its measuring face."
  (propertize (lispm-desktop--item-label (cdr item)) 'face 'lispm-ui-list))

(defun lispm-desktop--column-pitch (width height items)
  "Space ITEMS by their translated names within WIDTH by HEIGHT.
Keep saved anchors and expand only if all columns will fit."
  (let* ((columns (ceiling (length items) (lispm-desktop--rows height)))
         (room (- width (* 2 lispm-desktop-margin) lispm-desktop-column)))
    (if (<= columns 1)
        lispm-desktop-column
      (max lispm-desktop-column
           (min (/ room (1- columns))
                ;; Eight pixels of label padding and four between names.
                (+ 12 (cl-loop for item in items maximize
                               (string-pixel-width (lispm-desktop--label-text item)))))))))

(defun lispm-desktop--label-space (x y layout width height)
  "Return horizontal limits for the label at X Y in LAYOUT.
Split space with neighbours on overlapping rows, including icons
placed by hand before a language change.  WIDTH bounds the desktop
and HEIGHT is the full height of a cell."
  (let ((left 2) (right (- width 2)))
    (pcase-dolist (`(,_ ,other-x ,other-y) layout)
      (when (< (abs (- other-y y)) height)
        (let ((mid (/ (+ x other-x lispm-desktop-column) 2)))
          (cond ((< x other-x) (setq right (min right (- mid 2))))
                ((> x other-x) (setq left (max left (+ mid 2))))))))
    (cons left right)))

(defun lispm-desktop--column-place (index bottom &optional rows pitch)
  "Return the place of the INDEXth cell of the column, counted up from the
bottom corner when BOTTOM, else down from the top.  Past ROWS cells, as
many as the desktop's height holds, see `lispm-desktop--rows', the cells
go on in the next column inward from `lispm-desktop-icon-side'.
PITCH is the distance in pixels between columns."
  (pcase-let ((`(,_ . ,cell-height) (lispm-desktop--cell-size))
              (rows (or rows most-positive-fixnum)))
    (list (lispm-desktop-icon-side)
          (+ lispm-desktop-margin (* (/ index rows) (or pitch lispm-desktop-column)))
          (if bottom :bottom :top)
          (+ lispm-desktop-margin (* (% index rows) (+ cell-height lispm-desktop-gap))))))

(defun lispm-desktop--cell-free-p (xy taken &optional gap)
  "Return non-nil when a cell at XY, (X . Y), overlaps none of the cells at
TAKEN, a list of (X Y), nor comes within GAP pixels, by default none, of
one above or below it."
  (pcase-let ((`(,cell-width . ,cell-height) (lispm-desktop--cell-size)))
    (seq-every-p (pcase-lambda (`(,x ,y))
                   (or (>= (abs (- x (car xy))) cell-width)
                       (>= (abs (- y (cdr xy))) (+ cell-height (or gap 0)))))
                 taken)))

(defun lispm-desktop--fill-grid (width height items pitch)
  "Arrange ITEMS at PITCH on a desktop WIDTH by HEIGHT, or nil if full."
  (let* ((rows (lispm-desktop--rows height))
         (room (- width (* 2 lispm-desktop-margin) lispm-desktop-column))
         (limit (* rows (max 1 (1+ (/ room pitch)))))
         (indices (list 0 0))
         (top (seq-remove (lambda (item) (plist-get (cdr item) :bottom)) items))
         (bottom (reverse (seq-filter (lambda (item) (plist-get (cdr item) :bottom)) items)))
         (taken nil) (placed nil) (spots nil))
    ;; A resize may push one saved position onto another.
    (dolist (item items)
      (when-let* ((place (alist-get (car item) lispm-desktop-icon-places))
                  (xy (lispm-desktop--place-xy place width height))
                  ((lispm-desktop--cell-free-p xy taken)))
        (push (list (car xy) (cdr xy)) taken)
        (push (cons item (car taken)) placed)))
    ;; Fill the bottom corner first.  Stop at the real last column:
    ;; clamping later columns to the edge can cover a previous icon.
    (catch 'full
      (dolist (item (append bottom top))
        (unless (assq item placed)
          (let* ((bottom (plist-get (cdr item) :bottom))
                 (slot (if bottom 1 0))
                 (xy nil))
            (while (not xy)
              (when (>= (nth slot indices) limit) (throw 'full nil))
              (let* ((place (lispm-desktop--column-place (nth slot indices) bottom rows pitch))
                     (cell (lispm-desktop--place-xy place width height)))
                (cl-incf (nth slot indices))
                (when (lispm-desktop--cell-free-p cell taken lispm-desktop-gap)
                  (setq xy cell))))
            (push (list (car xy) (cdr xy)) taken)
            (push (cons item (car taken)) spots))))
      (append (nreverse placed) (seq-keep (lambda (item) (assq item spots)) items)))))

(defun lispm-desktop--compact-anchors (layout width height)
  "Honor saved positions that fit the compact LAYOUT in WIDTH by HEIGHT.
Check both the positions already taken and the slots still needed.  If an
anchor conflicts, leave this icon in its temporary slot without moving the
others or changing its saved position."
  (let ((taken nil) (result nil))
    (cl-loop for ((item x y) . rest) on layout
             for place = (alist-get (car item) lispm-desktop-icon-places)
             for xy = (and place (lispm-desktop--place-xy place width height))
             for position = (if (and xy
                                     (lispm-desktop--cell-free-p xy taken)
                                     (lispm-desktop--cell-free-p xy (mapcar #'cdr rest)))
                                (list (car xy) (cdr xy))
                              (list x y))
             do (push position taken)
             (push (cons item position) result))
    (nreverse result)))

(defun lispm-desktop--grid (width height)
  "Return (PITCH LAYOUT COMPACT) for a desktop WIDTH by HEIGHT.
If the translated names and saved positions cannot all fit, narrow
the columns.  Never rewrite saved positions for a temporary resize."
  (when (lispm-desktop-icon-side)
    (let* ((items (lispm-desktop--items))
           (pitch (lispm-desktop--column-pitch width height items))
           (layout (lispm-desktop--fill-grid width height items pitch))
           compact)
      (when (and (not layout) (> pitch lispm-desktop-column))
        (setq pitch lispm-desktop-column
              layout (lispm-desktop--fill-grid width height items pitch)))
      (unless layout
        ;; Saved anchors can fragment a very small desktop.  Distribute
        ;; columns over the available space for this render only.
        (let* ((cell (cdr (lispm-desktop--cell-size)))
               (rows (max 1 (/ height cell)))
               (columns (ceiling (length items) rows))
               (step (min (+ cell lispm-desktop-gap) (/ height rows)))
               (top (min lispm-desktop-margin (max 0 (/ (- height cell (* step (1- rows))) 2))))
               (stride (max 1 (min pitch (/ width (max 1 columns)))))
               ;; Only the 32-pixel icon has to fit between centres.  Its
               ;; nominal 80-pixel cell can extend past either edge.
               (room (- width lispm-desktop-column))
               (margin (min lispm-desktop-margin (floor (- room (* stride (1- columns))) 2)))
               (right (eq (lispm-desktop-icon-side) :right)))
          (setq compact t
                pitch stride
                layout (cl-loop for item in items for index from 0
                                for offset = (+ margin (* stride (/ index rows)))
                                collect (list item (if right (- room offset) offset)
                                              (+ top (* step (% index rows)))))))
        (setq layout (lispm-desktop--compact-anchors layout width height)))
      (list pitch layout compact))))

(defun lispm-desktop--layout (width height)
  "Return the list of (ITEM X Y) cells on a desktop WIDTH by HEIGHT.
X and Y are the cell's top left corner.  With no desktop icons, as
on Open Genera, return nil."
  (cadr (lispm-desktop--grid width height)))

(defun lispm-desktop--label-center (spec x)
  "Return where the name of the icon SPEC, its cell's left at X, is
centred: under the icon, unless SPEC's :label-center moved it, as for a
name too wide to stand whole there, see `lispm-desktop--svg'."
  (or (plist-get spec :label-center) (+ x (/ lispm-desktop-column 2))))

(defun lispm-desktop--label-style (spec)
  "Return the SVG attributes setting the name of the icon SPEC in its own
style: an alias's in italics, as Mac OS 9 set an alias's name; else none."
  (if (plist-get spec :alias) " font-style=\"italic\"" ""))

(defun lispm-desktop--icon-label (spec x y label-width family size ascent ground ink)
  "Return SVG of the name of the icon SPEC, its cell's top left at X, Y, in
INK on a GROUND rectangle, or on none when GROUND is nil.  LABEL-WIDTH,
FAMILY, SIZE and ASCENT measure and set it, centred as
`lispm-desktop--label-center' says, see `lispm-desktop--draw-icon'."
  (let* ((label-center (lispm-desktop--label-center spec x))
         (label-top (+ y lispm-desktop-icon-size 4)))
    (concat
     (when ground
       (format "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" fill=\"%s\"/>"
               (- label-center (/ label-width 2)) label-top label-width (+ size 4) ground))
     (format "<text x=\"%d\" y=\"%d\" font-family=\"%s\" font-size=\"%d\" text-anchor=\"middle\" fill=\"%s\"%s>%s</text>"
             label-center (+ label-top 2 ascent) (lispm-desktop--escape family) size ink
             (lispm-desktop--label-style spec) (lispm-desktop--escape (plist-get spec :label))))))

(cl-defgeneric lispm-desktop--draw-icon (spec x y selected label-width family size ascent)
  "Return SVG of the icon SPEC with its name, its cell's top left at X, Y,
darkened and its name inverted when SELECTED.  SPEC's :label is the name
as shown, in the language LispM speaks.  LABEL-WIDTH, FAMILY, SIZE and
ASCENT measure and set its name, centred as `lispm-desktop--label-center'
says; see `lispm-desktop--icon-label'."
  (let ((text (or (lispm-ui-color :text) "#000000"))
        (content (or (lispm-ui-color :content) "#FFFFFF")))
    (concat
     (lispm-desktop--nest (lispm-desktop--item-icon spec) selected
                          (- (+ x (/ lispm-desktop-column 2)) (/ lispm-desktop-icon-size 2)) y)
     (lispm-desktop--icon-label spec x y label-width family size ascent
                                (if selected text content) (if selected content text)))))

(defun lispm-desktop--coach-mark (width height origin)
  "Return SVG text of the coach mark, when it circles something on a
desktop WIDTH by HEIGHT pixels whose top left is at ORIGIN, (X . Y) on
its screen; else the empty string.  It circles (icon . KEY), the icon
KEY and its name, or (area . FUNCTION), the rectangle FUNCTION returns,
\(X Y WIDTH HEIGHT) on the screen counted as a child frame's position
is, or nil for none, as a window's: the mark lies on the desktop, under
whatever is over it.  The loop is kept within the desktop, flattened
where it would leave it.  See lispm-desktop-platinum-coach.el."
  (pcase (pcase lispm-desktop-platinum-coach-mark
           (`(icon . ,key)
            (pcase (assq key lispm-desktop--hits)
              (`(,_ ,left ,top ,right ,bottom) (list left top (- right left) (- bottom top)))))
           (`(area . ,function)
            (pcase (funcall function)
              (`(,x ,y ,w ,h) (list (- x (car origin)) (- y (cdr origin)) w h)))))
    (`(,x ,y ,w ,h)
     (pcase-let* ((pen 3)
                  (`(,left ,top ,box-width ,box-height)
                   (lispm-desktop-platinum-coach-mark-box x y w h 4))
                  ;; The pen and the loop's spread past the box.
                  (edge (+ pen 1))
                  (right (min (- width edge) (+ left box-width)))
                  (bottom (min (- height edge) (+ top box-height)))
                  (left (max edge left))
                  (top (max edge top)))
       (if (and (> right left) (> bottom top))
           (lispm-desktop-platinum-coach-mark-element left top (- right left) (- bottom top) pen)
         "")))
    (_ "")))

(defun lispm-desktop--svg (width height &optional picture origin)
  "Return the desktop drawn WIDTH by HEIGHT pixels, as SVG text, PICTURE
over it, by default `lispm-desktop-picture'.  Icons stand where
`lispm-desktop--layout' puts them; where each went is kept in
`lispm-desktop--hits'.  The coach mark goes over them, see
`lispm-desktop--coach-mark', the desktop's top left at ORIGIN, by
default 0, 0."
  (pcase-let* ((`(,family ,size ,ascent) (lispm-desktop--font))
               (layout (lispm-desktop--layout width height))
               (cell-height (+ lispm-desktop-icon-size 4 size 4))
               (parts nil))
    (setq lispm-desktop--hits nil)
    (pcase-dolist (`(,item ,x ,y) layout)
      (pcase-let* ((`(,key . ,spec) item)
                   (`(,left . ,right) (lispm-desktop--label-space x y layout width cell-height))
                   (label (lispm-desktop-platinum-fit
                           (lispm-desktop--label-text item) (max 0 (- right left 8))))
                   (label-width (+ 8 (string-pixel-width label)))
                   (center (+ x (/ lispm-desktop-column 2)))
                   (label-center (max (+ left (/ label-width 2))
                                      (min (- right (ceiling label-width 2)) center)))
                   (spec (plist-put (plist-put (copy-sequence spec) :label label)
                                    :label-center label-center)))
        (push (list key
                    (min (- center (/ lispm-desktop-icon-size 2)) (- label-center (/ label-width 2)))
                    y
                    (max (+ center (/ lispm-desktop-icon-size 2)) (+ label-center (ceiling label-width 2)))
                    (+ y cell-height))
              lispm-desktop--hits)
        (push (lispm-desktop--draw-icon spec x y (eq key lispm-desktop--selected)
                                        label-width family size ascent)
              parts)))
    (concat
     (format "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">"
             width height width height)
     (lispm-desktop--background width height picture)
     (apply #'concat (reverse parts))
     (lispm-desktop--coach-mark width height (or origin '(0 . 0)))
     "</svg>")))

(cl-defgeneric lispm-desktop--background (width height &optional picture)
  "Return SVG of the desktop's colour, PICTURE over it, WIDTH by HEIGHT."
  (concat (format "<rect width=\"%d\" height=\"%d\" fill=\"%s\"/>" width height (lispm-desktop--color))
          (or (lispm-desktop--picture width height picture) "")))

(defun lispm-desktop--copy-svgs (icon label)
  "Return the dragged copy of ICON over LABEL as two SVGs, (ICON . NAME):
the icon alone, and its name as a selected icon shows it, inverted.  Mac
OS 9's Drag Manager dragged an image of the two, translucent, without
the desktop between them."
  (pcase-let* ((`(,family ,size ,ascent) (lispm-desktop--font))
               (label-width (+ 8 (string-pixel-width (propertize label 'face 'lispm-ui-list))))
               (label-height (+ size 4))
               (s lispm-desktop-icon-size))
    (cons
     (format "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">%s</svg>"
             s s s s (lispm-desktop--nest icon nil 0 0))
     (concat
      (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">"
              label-width label-height label-width label-height)
      (format "<rect width=\"%d\" height=\"%d\" fill=\"%s\"/>" label-width label-height
              (or (lispm-ui-color :text) "#000000"))
      (format "<text x=\"%d\" y=\"%d\" font-family=\"%s\" font-size=\"%d\" text-anchor=\"middle\" fill=\"%s\">%s</text>"
              (/ label-width 2) (+ 2 ascent) (lispm-desktop--escape family) size
              (or (lispm-ui-color :content) "#FFFFFF") (lispm-desktop--escape label))
      "</svg>"))))

(defconst lispm-desktop-text-icon-size 16
  "Size in pixels the desktop's icons are drawn at on a text terminal, 2 by
4 pixels a cell; see `lispm-desktop--text-desktop'.  It is a whole part
of the icons' own sizes, so that none smears; smaller, they could no
longer be told apart.")

(cl-defgeneric lispm-desktop--text-desktop (width height &optional image)
  "Return the desktop as text WIDTH cells by HEIGHT lines, where images
cannot be shown, as on a text terminal.  Its icons are drawn in block
characters, see `lispm-ui-icon-picture', each over
its name: down the right edge from under the menu bar, on in a column to
the left where they run out of room, the Trash in the bottom corner; the
one selected darkened, its name inverted, as Mac OS 9 drew it.  They
are drawn `lispm-desktop-text-icon-size' pixels a side, in as many
columns as they need; on a terminal too small for that, as a character
each, see `lispm-ui-icon'.  Every cell of an icon and its
name carries its key as its `lispm-desktop-item' property, for the
mouse.
IMAGE, where given, is called with each icon drawn at that size, as
\(KEY NAME SELECTED LINE COLUMN COLUMNS ROWS): where it returns non-nil,
the terminal shows the icon NAME as an image COLUMNS by ROWS cells from
LINE, COLUMN, see `lispm-desktop-tty-images-show', and its cells are
left blank, for the image to lie on."
  (let* ((items (and (lispm-desktop-icon-side) (lispm-desktop--items)))
         (labels (mapcar (lambda (item) (concat " " (lispm-desktop--item-label (cdr item)) " ")) items))
         (picture-size (lispm-ui-text-size lispm-desktop-text-icon-size))
         (column (+ 2 (apply #'max (car picture-size) (or (mapcar #'string-width labels) '(0)))))
         (size (let ((rows (/ (1- height) (+ (cdr picture-size) 2))))
                 (and (> rows 0)
                      (<= (* column (ceiling (max 1 (length items)) (float rows))) (- width 2))
                      lispm-desktop-text-icon-size)))
         (lines (if size (cdr picture-size) 1))
         (per (+ lines 2))
         (bottoms (seq-filter (lambda (item) (plist-get (cdr item) :bottom)) items))
         ;; The bottom corner fills from the last line up.
         (bottom-top (- height 1 (* per (length bottoms))))
         (pieces nil))
    (cl-flet ((place (item label row slot)
                (let* ((left (if (eq (lispm-desktop-icon-side) :left)
                                 (+ 1 (* slot column))
                               (- width 2 (* (1+ slot) column))))
                       (selected (eq (car item) lispm-desktop--selected))
                       (icon (lispm-desktop--item-icon (cdr item)))
                       (picture (cond
                                 ((and size image
                                       (funcall image (car item) icon selected row
                                                (+ left (/ (- column (car picture-size)) 2))
                                                (car picture-size) lines))
                                  (make-list lines (make-string (car picture-size) ?\s)))
                                 ((and size (lispm-ui-icon-picture icon size selected
                                                                   (lispm-desktop--color))))
                                 (t (list (substring-no-properties (lispm-ui-icon icon))))))
                       (properties (list 'lispm-desktop-item (car item)
                                         'help-echo (lispm-desktop--item-help (cdr item)))))
                  (seq-do-indexed
                   (lambda (line index)
                     (push (list (+ row index (- lines (length picture)))
                                 (+ left (/ (- column (string-width line)) 2))
                                 (apply #'propertize line properties))
                           pieces))
                   picture)
                  (push (list (+ row lines) (+ left (max 0 (/ (- column (string-width label)) 2)))
                              (apply #'propertize label
                                     'face (let ((face (if selected 'lispm-desktop-label-selected
                                                         'lispm-desktop-label)))
                                             (if (plist-get (cdr item) :alias) (list 'italic face) face))
                                     properties))
                        pieces))))
      (let ((row 1) (slot 0) (bottom-row (1+ bottom-top)))
        (seq-mapn (lambda (item label)
                    (if (plist-get (cdr item) :bottom)
                        (progn (place item label bottom-row 0)
                               (setq bottom-row (+ bottom-row per)))
                      ;; A column runs down to the bottom corner's icons, or
                      ;; the screen's bottom.
                      (when (> (+ row per -1) (if (= slot 0) bottom-top (1- height)))
                        (setq slot (1+ slot) row 1))
                      (place item label row slot)
                      (setq row (+ row per))))
                  items labels)))
    ;; A text terminal keeps a window's last column for a long line's sign.
    (mapconcat #'identity (lispm-ui-text-compose (1- width) height pieces) "\n")))

(defvar lispm-desktop-render-debounce 0.03
  "Seconds to coalesce desktop surface renders during interactive resize.")

(defvar lispm-desktop--render-timer nil
  "Pending coalescing timer for `lispm-desktop--on-window-change'.")

(defvar-local lispm-desktop--render-key nil
  "Last desktop state key rendered in this buffer.")

(defun lispm-desktop--compute-render-key (window)
  "Return comparable key for the rendered state of desktop WINDOW, or nil."
  (when (and (window-live-p window)
             (not (and (consp lispm-desktop-platinum-coach-mark)
                       (eq (car lispm-desktop-platinum-coach-mark) 'area)))
             (lispm-desktop-icon-side))
    (lispm-desktop--icon-render-key window)))

(defun lispm-desktop--icon-render-key (window)
  "Return the inputs for drawing icons in WINDOW, even during a guide."
  (let* ((graphical (display-images-p))
         (edges (and graphical (window-inside-pixel-edges window))))
    (list (window-body-width window t) (1- (window-body-height window t))
          (and edges (cons (car edges) (cadr edges)))
          graphical (and (not graphical) (lispm-desktop-tty-images-p))
          lispm-ui-palette-generation
          lispm-desktop-look (bound-and-true-p lispm-desktop-language)
          lispm-desktop-color (and graphical (lispm-desktop--picture-in-use))
          lispm-desktop--scaled lispm-desktop--selected lispm-desktop--trash-full
          lispm-desktop-platinum-coach-mark lispm-desktop-aliases
          lispm-desktop-icon-places (lispm-desktop-icon-side)
          (lispm-desktop--browser-p) lispm-desktop-items)))

(defvar lispm-desktop--defer-render nil
  "While drawing, a function recording the latest requested desktop window.
Dynamically bound so callbacks from other buffers share the same guard.")

(defun lispm-desktop--render-target-p (window buffer)
  "Return non-nil if WINDOW still displays BUFFER."
  (and (window-live-p window) (eq (window-buffer window) buffer)))

(defun lispm-desktop--cancel-render ()
  "Cancel the pending desktop resize timer, if any."
  (when (timerp lispm-desktop--render-timer)
    (cancel-timer lispm-desktop--render-timer)
    (setq lispm-desktop--render-timer nil)))

(defun lispm-desktop--schedule-render (window buffer)
  "Redraw WINDOW after resize settles if it still displays BUFFER."
  (lispm-desktop--cancel-render)
  (let (timer)
    (setq timer
          (run-at-time
           (max 0 lispm-desktop-render-debounce) nil
           (lambda ()
             (when (eq timer lispm-desktop--render-timer)
               (setq lispm-desktop--render-timer nil)
               (when (lispm-desktop--render-target-p window buffer)
                 (lispm-desktop--render window)))))
          lispm-desktop--render-timer timer)))

(defun lispm-desktop--surface-image (window width height)
  "Build the desktop image for WINDOW at WIDTH by HEIGHT pixels."
  (let* ((in-use (lispm-desktop--picture-in-use))
         (lispm-desktop--picture-position (cdr in-use))
         (picture (and in-use (lispm-desktop--picture-file width height (car in-use))))
         (origin (window-inside-pixel-edges window)))
    (apply #'create-image
           (lispm-desktop--svg width height picture (cons (car origin) (cadr origin)))
           'svg t :scale 1 :ascent 100
           (when picture (list :base-uri picture)))))

(defun lispm-desktop--render-inputs (window)
  "Snapshot the size, cache key and uncached contents of WINDOW.
The Genera Listener deliberately has no reusable render key.  Compare
its input and output separately, including a change of question."
  (save-current-buffer
    (let ((key (lispm-desktop--compute-render-key window)))
      (list (window-body-width window t) (1- (window-body-height window t)) key
            (cond (key nil)
                  ((lispm-desktop-icon-side) (lispm-desktop--icon-render-key window))
                  (t (list lispm-desktop-look lispm-ui-palette-generation
                           (bound-and-true-p lispm-desktop-language)
                           lispm-desktop-platinum-coach-mark
                           (bound-and-true-p lispm-desktop-genera--listener-input)
                           (bound-and-true-p lispm-desktop-genera--listener-working-text)
                           (bound-and-true-p lispm-desktop-genera--listener-output)
                           (bound-and-true-p lispm-desktop-genera--listener-ai-active)
                           (when (fboundp 'lispm-desktop-genera--approval-token)
                             (lispm-desktop-genera--approval-token)))))))))

(defun lispm-desktop--render-current-p (window buffer inputs)
  "Return non-nil if WINDOW still shows BUFFER with the same INPUTS."
  (and (lispm-desktop--render-target-p window buffer)
       (equal inputs (lispm-desktop--render-inputs window))))

(defun lispm-desktop--replace-surface (window buffer inputs page icons &optional native-root)
  "Install PAGE and TTY ICONS in BUFFER if WINDOW still matches INPUTS.
When NATIVE-ROOT is non-nil, PAGE is native Genera root text.
Return non-nil on success.  A resize during insertion cancels the edit
just like an error, but requests another pass instead of signaling."
  (with-current-buffer buffer
    (pcase-let* ((`(,width ,height ,key . ,_) inputs)
                 (inhibit-read-only t)
                 (old-point (point))
                 (old-cursor (window-point window))
                 (old-start (window-start window))
                 (old-scroll (window-hscroll window))
                 (old-icons nil)
                 (placing nil)
                 (committed nil))
      (unwind-protect
          (setq committed
                (catch 'lispm-desktop-stale
                  (atomic-change-group
                    (save-current-buffer (erase-buffer))
                    (let ((pt (save-current-buffer
                                (lispm-desktop--insert-page page width height native-root))))
                      (unless (lispm-desktop--render-current-p window buffer inputs)
                        (throw 'lispm-desktop-stale nil))
                      (save-current-buffer
                        (cond
                         (native-root
                          (when lispm-desktop--image
                            (image-flush lispm-desktop--image (window-frame window))))
                         ((stringp page)
                          (setq old-icons lispm-desktop-tty-images--wanted
                                placing t)
                          (lispm-desktop-tty-images-show window icons))
                         (t
                          ;; Each drawing is a new image as large as the window; the
                          ;; last one is let go at once, or a drag would heap them up.
                          ;; It is let go from the desktop's frame, which Emacs then
                          ;; draws anew: the new image may take the last one's place
                          ;; in the image cache, and so look the same to redisplay.
                          ;; From every frame, the frame drawn anew would be the
                          ;; first that shares the cache, not the desktop's.
                          (when lispm-desktop--image
                            (image-flush lispm-desktop--image (window-frame window))))))
                      (unless (lispm-desktop--render-current-p window buffer inputs)
                        (throw 'lispm-desktop-stale nil))
                      (goto-char pt)
                      (when (or (not (and (> (buffer-size) 0)
                                          (get-text-property (point-min) 'lispm-desktop-native-root)))
                                (<= (count-lines (point-min) (point-max))
                                    (window-body-height window)))
                        (set-window-start window (point-min) t))
                      (set-window-point window pt)
                      (set-window-hscroll window 0)
                      (setq lispm-desktop--image (unless (stringp page) page)
                            lispm-desktop--render-key key
                            lispm-desktop--drawn-coach-mark lispm-desktop-platinum-coach-mark)
                      t))))
        ;; Undo restores text and properties but can move point to the start.
        (unless committed
          ;; Other windows can update their placements during this draw.
          (when placing
            (let ((ours (lambda (entry) (eq (nth 4 entry) window))))
              (setq lispm-desktop-tty-images--wanted
                    (append (seq-remove ours lispm-desktop-tty-images--wanted)
                            (seq-filter ours old-icons)))))
          (when (buffer-live-p buffer)
            (goto-char old-point)
            (when (lispm-desktop--render-target-p window buffer)
              (set-window-start window old-start t)
              (set-window-point window old-cursor)
              (set-window-hscroll window old-scroll))))))))

(defun lispm-desktop--insert-page (page width height &optional native-root)
  "Insert PAGE at WIDTH by HEIGHT in the desktop and return the cursor position.
When NATIVE-ROOT is non-nil, locate the welcome cursor property in PAGE."
  (or (cond ((stringp page)
             (insert page)
             (when native-root
               (text-property-any (point-min) (point-max)
                                  'lispm-desktop-welcome-cursor t)))
            ((fboundp 'lispm-desktop-genera-insert-canvas)
             (lispm-desktop-genera-insert-canvas
              page width height (bound-and-true-p lispm-desktop-genera--welcome-cursor-xy)
              (not lispm-desktop-platinum-coach-mark)))
            (t (insert (propertize " " 'display page 'pointer 'arrow))))
      (point-min)))

(defun lispm-desktop--render-pass (window &optional replay)
  "Draw WINDOW once and return the next requested window, if any.
On REPLAY, absorb only repeated requests for an unchanged page."
  (pcase-let* ((pending nil)
               (lispm-desktop--defer-render (lambda (target) (setq pending target)))
               (buffer (current-buffer))
               (inputs (lispm-desktop--render-inputs window))
               (`(,width ,height . ,_) inputs)
               ;; The SVG and text builders also compute the active hit regions.
               (previous (cl-loop for name in '(lispm-desktop--hits
                                                lispm-desktop--image
                                                lispm-desktop--render-key
                                                lispm-desktop--drawn-coach-mark
                                                lispm-desktop-genera--welcome-cursor-xy
                                                lispm-desktop-genera--welcome-hits
                                                lispm-desktop-genera--welcome-output-truncated-p)
                                  when (boundp name) collect (cons name (symbol-value name))))
               (icons nil) (committed nil))
    (unwind-protect
        (progn
          (setq-local lispm-desktop-genera--welcome-cursor-xy nil)
          ;; A callback can select another buffer while building the page.
          ;; Only the original desktop may receive the destructive replacement.
          (let* ((native-root (and (fboundp 'lispm-desktop-genera--native-root-p)
                                   (lispm-desktop-genera--native-root-p window)))
                 (page (save-current-buffer
                         (cond
                          (native-root
                           (lispm-desktop-genera-root-text
                            (window-body-width window) (window-body-height window)
                            (and (display-images-p (window-frame window))
                                 (lispm-desktop-genera--welcome-logo window))))
                          ((display-images-p)
                           (lispm-desktop--surface-image window width height))
                          (t
                           (lispm-desktop--text-desktop
                            width height (and (lispm-desktop-tty-images-p)
                                              (lambda (&rest icon) (push icon icons) t))))))))
            (when (and (or replay (not (lispm-desktop--render-target-p pending buffer)))
                       (lispm-desktop--render-current-p window buffer inputs))
              (setq committed
                    (lispm-desktop--replace-surface
                     window buffer inputs page icons native-root)))
            (cond ((and (lispm-desktop--render-target-p pending buffer)
                        (not (and committed replay (eq pending window))))
                   pending)
                  ((and (not committed) (lispm-desktop--render-target-p window buffer))
                   window))))
      (when (and (not committed) (buffer-live-p buffer))
        (with-current-buffer buffer
          (dolist (entry previous)
            (set (car entry) (cdr entry))))))))

(defun lispm-desktop--render (&optional window)
  "Draw the desktop for WINDOW, by default the window showing it.
Where images cannot be shown, it is drawn in text, see
`lispm-desktop--text-desktop'."
  (let* ((buffer (lispm-desktop-buffer))
         (window (or window (get-buffer-window buffer t))))
    (when (lispm-desktop--render-target-p window buffer)
      (if lispm-desktop--defer-render
          (funcall lispm-desktop--defer-render window)
        (lispm-desktop--cancel-render)
        (with-current-buffer buffer
          ;; Replay at most once.  A resize during the replay can wait
          ;; for the normal debounce instead of blocking the event loop.
          (when-let* ((next (lispm-desktop--render-pass window))
                      ((lispm-desktop--render-target-p next buffer))
                      (later (lispm-desktop--render-pass next t))
                      ((lispm-desktop--render-target-p later buffer)))
            (lispm-desktop--schedule-render later buffer)))))))

(defun lispm-desktop--on-window-change (&optional window-or-frame)
  "Coalesce desktop renders triggered by WINDOW-OR-FRAME size or buffer changes."
  (let* ((buf (lispm-desktop-buffer))
         (win (if (lispm-desktop--render-target-p window-or-frame buf)
                  window-or-frame
                (get-buffer-window buf t))))
    (when (window-live-p win)
      (if lispm-desktop--defer-render
          (funcall lispm-desktop--defer-render win)
        (with-current-buffer buf
          (let ((key (lispm-desktop--compute-render-key win)))
            ;; A drag can return to the size already drawn.  Cancel a stale
            ;; request even then, instead of rebuilding the same large SVG.
            (lispm-desktop--cancel-render)
            (unless (and (> (buffer-size) 0) key (equal key lispm-desktop--render-key))
              (if (and (not noninteractive) (> (buffer-size) 0) (> lispm-desktop-render-debounce 0))
                  (lispm-desktop--schedule-render win buf)
                (lispm-desktop--render win)))))))))

(provide 'lispm-desktop-surface-render)
;;; lispm-desktop-surface-render.el ends here
