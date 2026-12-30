;;; lispm-desktop-store-details.el --- Details for Store  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loaded by lispm-desktop-store.el.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'package)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-desktop-needs)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-catalog)
(require 'lispm-desktop-markdown)
(require 'lispm-desktop-tty-images)
(require 'lispm-desktop-store-catalog "store/lispm-desktop-store-catalog")
(require 'lispm-desktop-store-grid "store/lispm-desktop-store-grid")
(require 'lispm-desktop-store-job "store/lispm-desktop-store-job")
(require 'lispm-desktop-store-jobs "store/lispm-desktop-store-jobs")
(require 'lispm-desktop-store-packages "store/lispm-desktop-store-packages")

(declare-function lispm-desktop-store--install-commands "store/lispm-desktop-store-commands" (props))
(defvar lispm-desktop-store-page-map)
(defvar lispm-desktop-store--selected)
(defvar lispm-desktop-store-margin)
(defvar lispm-desktop-store-tile-height)

;;;;; An item's page

(defconst lispm-desktop-store-head-height 92
  "Height in pixels of the head of an item's page: its icon, name and more.")

(defconst lispm-desktop-store-row-height 16
  "Height in pixels of a line of text of an item's page.")

(defun lispm-desktop-store--pieces (word width face)
  "Return WORD in FACE, under the faces of its own, cut into pieces of at
most WIDTH pixels, after a slash or a hyphen where one is: a file name
or a URL, as an error names.  A word that fits is its own piece; so is a
character, however narrow WIDTH, so that cutting ends."
  (let ((pieces nil))
    (cl-flet ((fits (text) (<= (lispm-ui-text-width text face) width)))
      (while (and (> (length word) 1) (not (fits word)))
        (let* ((fit (let ((n (1- (length word))))
                      (while (and (> n 1) (not (fits (substring word 0 n))))
                        (setq n (1- n)))
                      n))
               (cut (or (when-let* ((at (string-match-p "[/-][^/-]*\\'" (substring word 0 fit)))
                                    ((> at 0)))
                          (1+ at))
                        fit)))
          (push (substring word 0 cut) pieces)
          (setq word (substring word cut)))))
    (nreverse (cons word pieces))))

(defun lispm-desktop-store--wrap (text width face)
  "Return TEXT in FACE, under the faces of its own, broken into lines of
at most WIDTH pixels, between words or the characters of Chinese and
Japanese, and where it holds a newline; a word too long for a line is
cut, see `lispm-desktop-store--pieces'.  The lines keep TEXT's
properties."
  (unless (member text '(nil ""))
    (mapcan (lambda (paragraph)
              (mapcan (lambda (line) (lispm-desktop-store--pieces line width face))
                      (or (lispm-ui-text-wrap
                           paragraph
                           (lambda (line) (<= (lispm-ui-text-width line face) width)))
                          (list ""))))
            (split-string text "\n"))))

(defun lispm-desktop-store--where (props)
  "Return where the item of PROPS, installed, lives, in words."
  (let ((package (lispm-desktop-store--package-name (plist-get props :package)))
        (feature (plist-get props :feature)))
    (cond ((when-let* ((desc (and package (cadr (assq package package-alist)))))
             (abbreviate-file-name (package-desc-dir desc))))
          ((when-let* ((library (and feature (locate-library (symbol-name feature)))))
             (abbreviate-file-name (file-name-directory library))))
          ((null package) "Emacs")
          (t "–"))))

(defun lispm-desktop-store--license (license)
  "Return LICENSE, an SPDX expression, as an item's information shows it: a
licence SPDX does not list, LicenseRef-NAME, in words."
  (if license
      (replace-regexp-in-string "LicenseRef-\\([-.A-Za-z0-9]+\\)"
                                (lambda (ref) (string-replace "-" " " (match-string 1 ref)))
                                license t t)
    "–"))

(defun lispm-desktop-store--fields (id)
  "Return the information shown of the item ID, as (LABEL VALUE), in the
language LispM speaks."
  (let* ((props (cdr (assq id (lispm-desktop-store-items))))
         (installed (lispm-desktop-store--installed id))
         (program (lispm-desktop-store--missing-program props)))
    `((,(lispm-desktop-tr "Category:")
       ,(or (lispm-desktop-store--category-name (lispm-desktop-store--category-of props)) "–"))
      (,(lispm-desktop-tr "Version:") ,(lispm-desktop-store--version id props))
      (,(lispm-desktop-tr "Status:")
       ,(cond ((lispm-desktop-store--job id) (lispm-desktop-store--progress (lispm-desktop-store--job id)))
              ((lispm-desktop-store-update-available-p id) (lispm-desktop-tr "Installed; an update is ready"))
              (installed (lispm-desktop-tr "Installed"))
              ((lispm-desktop-store--newer-emacs props)
               (lispm-desktop-tr "Needs Emacs %d" (lispm-desktop-store--newer-emacs props)))
              (program (lispm-desktop-tr "Needs %s, not on PATH" program))
              (t (lispm-desktop-tr "Not installed"))))
      (,(lispm-desktop-tr "Developer:") ,(or (plist-get props :author) "–"))
      (,(lispm-desktop-tr "Licence:") ,(lispm-desktop-store--license (plist-get props :license)))
      ,@(when-let* ((requires (plist-get props :requires)))
          `((,(lispm-desktop-tr "Requires:")
             ,(mapconcat (lambda (other)
                           (or (plist-get (cdr (assq other (lispm-desktop-store-items))) :name)
                               (symbol-name other)))
                         requires ", "))))
      ,@(when-let* ((needs (append (ensure-list (plist-get props :program))
                                   (mapcar #'cadr (plist-get props :needs)))))
          `((,(lispm-desktop-tr "Needs:") ,(string-join needs ", "))))
      (,(lispm-desktop-tr "From:") ,(lispm-desktop-store--origin props))
      (,(lispm-desktop-tr "Where:") ,(if installed (lispm-desktop-store--where installed) "–")))))

(defun lispm-desktop-store--notes (props)
  "Return what the item of PROPS lacks, in sentences of the language LispM
speaks, each after two spaces, or \"\": how to install the program it
needs when PATH lacks it, and what of its needs is missing."
  (concat (when-let* ((emacs (lispm-desktop-store--newer-emacs props)))
            (concat "  " (lispm-desktop-tr "It runs in Emacs %d or later; this is Emacs %s.  The Kernel panel of Control Panels switches LispM to it."
                                           emacs emacs-version)))
          (when-let* ((program (lispm-desktop-store--missing-program props)))
            (concat "  " (if-let* ((install (plist-get props :install)))
                             (lispm-desktop-tr "It needs %s, which is not on PATH; install it with: %s"
                                               program install)
                           (lispm-desktop-tr "It needs %s, which is not on PATH." program))))
          (mapconcat (lambda (need)
                       (unless (lispm-desktop-needs-present-p need)
                         (concat "  " (lispm-desktop-needs-text nil need))))
                     (plist-get props :needs))
          (when-let* (((not (lispm-desktop-store--missing-program props)))
                      ((not (lispm-desktop-store--needs-to-install props)))
                      (install (lispm-desktop-store--install-commands props)))
            (concat "  " (lispm-desktop-tr "Install them with: %s" install)))))

(defun lispm-desktop-store--description (props)
  "Return the description of the item of PROPS, as its catalog gives it,
with what it lacks, see `lispm-desktop-store--notes'."
  (concat (or (lispm-desktop-store-item-description props) "")
          (lispm-desktop-store--notes props)))

(defvar lispm-desktop-store--abouts (make-hash-table :test #'equal)
  "The introductions read, by (FILE . MODIFIED): their blocks.")

(defun lispm-desktop-store--about-file (props)
  "Return the file of the introduction of the item of PROPS in its
catalog's clone, in the language LispM speaks where the catalog has it
translated, or nil when the clone holds none."
  (when-let* ((name (plist-get props :about))
              ((lispm-desktop-catalog-safe-file-p name))
              ((plist-get props :catalog)))
    (seq-find #'file-readable-p
              (list (lispm-desktop-store--file
                     props (format "about/%s.%s.md" name (lispm-desktop-current-language)))
                    (lispm-desktop-store--file props (format "about/%s.md" name))))))

(defun lispm-desktop-store--about (props)
  "Return the blocks of the introduction of the item of PROPS, Markdown
read as lispm-desktop-markdown.el reads it, or nil when it has none.  It
is read again once its file changed."
  (when-let* ((file (lispm-desktop-store--about-file props)))
    (with-memoization (gethash (cons file (file-attribute-modification-time (file-attributes file)))
                               lispm-desktop-store--abouts)
      (condition-case err
          (lispm-desktop-catalog--about-blocks file)
        (error (message (lispm-desktop-tr "App Store: cannot read %s: %s") file (error-message-string err))
               nil)))))

(defun lispm-desktop-store--banner (props)
  "Return the file of the banner of the item of PROPS in its catalog's
clone, or nil when the clone holds none."
  (when-let* ((name (plist-get props :banner))
              ((lispm-desktop-catalog-safe-file-p name))
              ((plist-get props :catalog))
              (file (lispm-desktop-store--file props (format "banners/%s.svg" name)))
              ((file-readable-p file)))
    file))

(defconst lispm-desktop-store-picture-scale 3
  "Most times its own pixels an SVG of pixels, as a banner, is drawn, in
a window wide enough, unless it says it is larger.")

(defun lispm-desktop-store--picture-size (file room)
  "Return the size to draw the picture FILE at on an item's page, ROOM
pixels wide, as (WIDTH . HEIGHT), or nil when it cannot be read.  An SVG
of pixels, as a banner, is drawn at a whole multiple of its pixels, as
large as fits, up to `lispm-desktop-store-picture-scale' times them, but
never smaller than its size, unless narrower to fit; another picture at
its size, or narrower to fit."
  (when-let* ((size (if (string-suffix-p ".svg" file)
                        (when-let* ((dom (lispm-ui-svg-dom file)))
                          (let* ((box (mapcar #'string-to-number
                                              (split-string (or (dom-attr dom 'viewBox) "") "[ ,]+" t)))
                                 (width (string-to-number (or (dom-attr dom 'width) "0")))
                                 (height (string-to-number (or (dom-attr dom 'height) "0"))))
                            (cond ((and (= (length box) 4) (> (nth 2 box) 0) (> (nth 3 box) 0))
                                   (list (nth 2 box) (nth 3 box) (max width (nth 2 box))))
                                  ((and (> width 0) (> height 0)) (list width height width)))))
                      (ignore-errors (pcase-let ((`(,w . ,h) (image-size (create-image file) t)))
                                       (list w h w)))))
              ((> (car size) 0)))
    (pcase-let* ((`(,unit ,unit-height ,own) size)
                 (width (cond ((< room own) room)
                              ((string-suffix-p ".svg" file)
                               (* unit (min (floor room unit)
                                            (max lispm-desktop-store-picture-scale (floor own unit)))))
                              (t own))))
      (cons (round width) (round (* width (/ (float unit-height) unit)))))))

(defun lispm-desktop-store--failure (id)
  "Return why installing or updating the item ID failed, as sentences to
put before its description, in the language LispM speaks, or \"\"."
  (let ((job (lispm-desktop-store--job id)))
    (if (and job (eq (lispm-desktop-store-job-state job) 'failed))
        (let ((why (string-trim-right (lispm-desktop-store-job-error job) "[ .]+")))
          (concat (if (eq (lispm-desktop-store-job-action job) 'install)
                      (lispm-desktop-tr "It could not be installed: %s." why)
                    (lispm-desktop-tr "It could not be updated: %s." why))
                  "  "))
      "")))

(defun lispm-desktop-store--head (id)
  "Return what the head of the page of the item ID shows, as a plist: its
:icon, :name, :subtitle, the name of its :catalog, and while it is
installed or updated, how far, :progress, as its tile shows it."
  (let* ((item (assq id (lispm-desktop-store-items)))
         (tile (lispm-desktop-store--tile item)))
    (list :icon (plist-get tile :icon) :name (plist-get tile :name) :subtitle (plist-get tile :subtitle)
          :catalog (lispm-desktop-store--catalog-name (plist-get (cdr item) :catalog))
          :progress (plist-get tile :progress))))

(defconst lispm-desktop-store-markdown-indent 18
  "Pixels a list's items and a quote's lines stand in from what holds them.")

(defconst lispm-desktop-store-heading-heights '((1 . 28) (2 . 22) (3 . 18))
  "Height in pixels of a line of a heading of each level of an item's
introduction; one deeper is a third level's.")

(defconst lispm-desktop-store-code-height 15
  "Height in pixels of a line of code of an item's introduction.")

(defun lispm-desktop-store--in-face (text face)
  "Return TEXT with FACE under the faces of its own."
  (let ((text (copy-sequence text)))
    (add-face-text-property 0 (length text) face t text)
    text))

(defun lispm-desktop-store--links-of (line x face)
  "Return where the links of LINE, drawn in FACE from X, stand on its row,
as (FROM TO URL)s."
  (let ((links nil) (at 0))
    (while (setq at (text-property-not-all at (length line) 'lispm-desktop-markdown-link nil line))
      (let ((end (next-single-property-change at 'lispm-desktop-markdown-link line (length line))))
        (push (list (+ x (lispm-ui-text-width (substring line 0 at) face))
                    (+ x (lispm-ui-text-width (substring line 0 end) face))
                    (get-text-property at 'lispm-desktop-markdown-link line))
              links)
        (setq at end)))
    (nreverse links)))

(defun lispm-desktop-store--text-rows (text x room face &optional height bars)
  "Return the rows of TEXT broken into lines ROOM pixels wide in FACE, from
X, HEIGHT pixels tall, by default `lispm-desktop-store-row-height', BARS
the quotes' bars beside them: a row a line, its links where they stand."
  (mapcar (lambda (line)
            (list :height (or height lispm-desktop-store-row-height) :text line :face face :x x
                  :links (lispm-desktop-store--links-of line x face) :bars bars))
          (lispm-desktop-store--wrap text room face)))

(defun lispm-desktop-store--markdown-rows (blocks props x room face &optional bars)
  "Return the rows of an item's page showing BLOCKS, of the introduction
of the item of PROPS, from X, ROOM pixels wide, in FACE, as
`lispm-desktop-store--page-rows' makes rows: a line a row, a space
between blocks, a list's items and a quote's blocks further in, a
quote's bars beside them, BARS those of the quotes holding BLOCKS."
  (let ((rows nil)
        (indent lispm-desktop-store-markdown-indent))
    (cl-flet ((add (more) (setq rows (append (reverse more) rows)))
              (gap (height) (push (list :height height :bars bars) rows)))
      (dolist (block blocks)
        (when rows
          (gap 6))
        (pcase block
          (`(heading ,level ,text)
           (when (and rows (<= level 2))
             (gap 6))
           (add (mapcar (lambda (row) (append row '(:heading t)))
                        (lispm-desktop-store--text-rows
                         (lispm-desktop-store--in-face text (lispm-desktop-markdown-heading-face level))
                         x room face (alist-get (min level 3) lispm-desktop-store-heading-heights) bars))))
          (`(paragraph ,text)
           (add (lispm-desktop-store--text-rows text x room face nil bars)))
          (`(code ,_ ,text)
           (let ((band (cons x room)))
             (push (list :height 4 :code band :bars bars) rows)
             (dolist (line (split-string text "\n"))
               (push (list :height lispm-desktop-store-code-height :code band :bars bars :x (+ x 8) :face face
                           :text (lispm-desktop-platinum-fit
                                  (propertize line 'face (list 'lispm-desktop-markdown-code face))
                                  (- room 16)))
                     rows))
             (push (list :height 4 :code band :bars bars) rows)))
          (`(blockquote ,inner)
           (add (lispm-desktop-store--markdown-rows inner props (+ x indent) (- room indent) face
                                                    (append bars (list x)))))
          (`(list ,start ,items)
           (let ((number (or start 1)))
             (dolist (item items)
               (let* ((more (lispm-desktop-store--markdown-rows item props (+ x indent) (- room indent)
                                                                face bars))
                      (first (seq-find (lambda (row) (plist-get row :text)) more)))
                 (when first
                   (nconc first (list :marker (if start (format "%d." number) "•") :marker-x x)))
                 (add more)
                 (gap 2)
                 (cl-incf number)))))
          (`(rule)
           (push (list :height 13 :rule t :x x :room room :bars bars) rows))
          (`(image ,alt ,source)
           (let* ((file (and (lispm-desktop-catalog-safe-file-p source)
                             (not (string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*:" source))
                             (plist-get props :catalog)
                             (lispm-desktop-store--file props source)))
                  (size (and file (file-readable-p file) (lispm-desktop-store--picture-size file room))))
             (if size
                 (push (list :height (cdr size) :picture file :size size :x x :bars bars) rows)
               (add (lispm-desktop-store--text-rows
                     (propertize (format "[%s]" alt) 'face 'lispm-desktop-markdown-emphasis)
                     x room face nil bars))))))))
    (nreverse rows)))

(defun lispm-desktop-store--page-rows (id width)
  "Return the rows of the page of the item ID, the window WIDTH pixels
wide: its head, its banner, a rule, what it lacks, its introduction, or
its description where it has none, the skills it gives agents, its
information a field each.  They
are shown in pages, see `lispm-desktop-store--item-pages'.  Each row is
a plist: its :height, and :head, :banner, :rule, :picture, :text or
:label and :value; :x, the text's left; its :links, where they stand,
as (FROM TO URL)s; a list item's :marker at :marker-x; a quote's :bars,
the x of each; :code, the band behind a block of code, (X . WIDTH);
:heading, on a heading's line."
  (let* ((props (cdr (assq id (lispm-desktop-store-items))))
         (gx (car (lispm-desktop-store--grid width)))
         (room (- width gx lispm-desktop-store-margin))
         (face 'lispm-ui-list)
         (small 'lispm-ui-small)
         (fields (lispm-desktop-store--fields id))
         ;; The labels' right edge: past the widest, as a translation may
         ;; be wider than the room English takes.
         (label-end (apply #'max 72 (mapcar (lambda (field)
                                               (+ 4 (lispm-ui-text-width
                                                     (propertize (car field) 'face 'bold) small)))
                                             fields)))
         (about (lispm-desktop-store--about props))
         (banner (lispm-desktop-store--banner props))
         ;; A banner runs into the margin on the right: a pixel banner
         ;; is drawn twice its pixels in a window of the default width.
         (size (and banner (lispm-desktop-store--picture-size banner (- width gx 4))))
         (notes (string-trim (concat (lispm-desktop-store--failure id) (lispm-desktop-store--notes props))))
         (rows `((:height ,lispm-desktop-store-head-height :head ,(lispm-desktop-store--head id))
                 ,@(when size
                     (list (list :height (+ (cdr size) 8) :banner banner :size size
                                 :modified (file-attribute-modification-time (file-attributes banner)))))
                 (:height 13 :rule t)
                 ,@(if (not about)
                       (lispm-desktop-store--text-rows (concat (lispm-desktop-store--failure id)
                                                               (lispm-desktop-store--description props))
                                                       gx room face)
                     (append (unless (string-empty-p notes)
                               (append (lispm-desktop-store--text-rows notes gx room face)
                                       (list (list :height 10))))
                             (lispm-desktop-store--markdown-rows about props gx room face)))
                 ,@(when-let* ((skills (lispm-desktop-store--skill-lines id)))
                     (cons (list :height 10)
                           (mapcan (lambda (line) (lispm-desktop-store--text-rows line gx room face)) skills)))
                 (:height 14)
                 (:height ,(alist-get 2 lispm-desktop-store-heading-heights) :x ,gx :face ,face
                          :text ,(propertize (lispm-desktop-tr "Information")
                                             'face (lispm-desktop-markdown-heading-face 2))
                          :heading t)
                 (:height 4)
                 ,@(mapcar (pcase-lambda (`(,label ,value))
                             (list :height lispm-desktop-store-row-height :label label :label-end label-end
                                   :value (lispm-desktop-platinum-fit (propertize value 'face small)
                                                                      (- room label-end 8))))
                           fields))))
    rows))

;;;;; An item's page in pages
;; The window never scrolls: an item's page longer than the grid's page
;; shows in pages as tall as the grid's, turned as the grid's are, so
;; that the push buttons under it stay where they are.

(defvar-local lispm-desktop-store--page-number 0
  "Which page of an item's page shows, the first 0.")

(defvar-local lispm-desktop-store--page-count 1
  "How many pages the item's page shown takes, as last drawn.")

(defun lispm-desktop-store--gap-p (row)
  "Return non-nil when ROW of an item's page shows nothing of its own: a
space between blocks, a quote's bars beside it maybe."
  (and row (cl-loop for (key _) on row by #'cddr always (memq key '(:height :bars)))))

(defun lispm-desktop-store--fit-row (row height)
  "Return ROW of an item's page no taller than HEIGHT pixels: a picture
taller is drawn smaller, as wide as keeps its shape."
  (let ((size (plist-get row :size))
        (tall (plist-get row :height)))
    (if (not (and size (> tall height)))
        row
      (let* ((around (- tall (cdr size)))
             (h (max 1 (- height around)))
             (w (max 1 (round (* (car size) (/ (float h) (cdr size))))))
             (row (copy-sequence row)))
        (plist-put (plist-put row :size (cons w h)) :height (+ h around))))))

(defun lispm-desktop-store--paginate (rows height)
  "Return ROWS of an item's page in pages HEIGHT pixels tall, each a list
of rows ending in a blank row as tall as it lacks: as many rows a page
as fit, a picture taller than a page drawn smaller.  No page but the
first starts with a space, and a heading goes over to the next page
with the row it heads."
  (let ((pages nil) (page nil) (used 0))
    (cl-flet ((add (row)
                (push row page)
                (cl-incf used (plist-get row :height)))
              (drop ()
                (cl-decf used (plist-get (car page) :height))
                (pop page))
              (close ()
                (push (nreverse (if (< used height) (cons (list :height (- height used)) page) page)) pages)
                (setq page nil used 0)))
      (dolist (row rows)
        (let* ((row (lispm-desktop-store--fit-row row height))
               (tall (plist-get row :height)))
          (when (and page (> (+ used tall) height))
            (let ((carried nil))
              (while (lispm-desktop-store--gap-p (car page))
                (drop))
              (while (and (cdr page) (plist-get (car page) :heading)
                          (<= (+ (plist-get (car page) :height) tall
                                 (apply #'+ (mapcar (lambda (row) (plist-get row :height)) carried)))
                              height))
                (push (drop) carried))
              (close)
              (mapc #'add carried)))
          (unless (and (null page) pages (lispm-desktop-store--gap-p row))
            (add row))))
      (when (or page (null pages))
        (close))
      (nreverse pages))))

(defun lispm-desktop-store--item-pages (id width height categories)
  "Return the pages of the page of the item ID, the window WIDTH by HEIGHT
pixels, listing CATEGORIES, a count, at its left: its rows, see
`lispm-desktop-store--page-rows', in pages that end where the grid's page
ends, see `lispm-desktop-store--paginate'."
  (lispm-desktop-store--paginate
   (lispm-desktop-store--page-rows id width)
   (* lispm-desktop-store-tile-height
      (lispm-desktop-store--page-lines height categories lispm-desktop-store--rows-height))))

(defun lispm-desktop-store--page-of-pages (pages)
  "Return the page of PAGES, an item's page's, to show: the one
`lispm-desktop-store--page-number' says, the last when there are fewer;
count them in `lispm-desktop-store--page-count'."
  (setq lispm-desktop-store--page-count (max 1 (length pages))
        lispm-desktop-store--page-number (min lispm-desktop-store--page-number
                                              (1- lispm-desktop-store--page-count)))
  (nth lispm-desktop-store--page-number pages))

(defun lispm-desktop-store--text-pages (lines size)
  "Return LINES of an item's page on a text terminal in pages of SIZE
lines; no page but the first starts with a blank line."
  (let ((pages nil))
    (while lines
      (when pages
        (while (and lines (string-empty-p (car lines)))
          (pop lines)))
      (when lines
        (push (seq-take lines size) pages)
        (setq lines (nthcdr size lines))))
    (nreverse pages)))

(defun lispm-desktop-store--draw-head (svg palette x width head)
  "Draw HEAD, as `lispm-desktop-store--head' makes it, on SVG from X, the
page WIDTH pixels wide: the icon twice its size, the name large, the
subtitle and the catalog under it, and the progress bar while the item
is installed or updated."
  (let* ((tx (+ x 80))
         (room (- width tx lispm-desktop-store-margin))
         (text (plist-get palette :text))
         (grey (lispm-ui-grey palette #x66))
         (small 'lispm-ui-small))
    (lispm-desktop-store--draw-icon svg (lispm-ui-icon-file (plist-get head :icon)) x 10 64)
    (lispm-ui-svg-content
     svg (lispm-desktop-store--fit (plist-get head :name) room '(:weight bold :height 1.5))
     tx 10 26 text 'lispm-ui-list)
    (when-let* ((subtitle (plist-get head :subtitle)))
      (lispm-ui-svg-content svg (lispm-desktop-store--fit subtitle room small)
                            tx 38 14 grey small))
    (lispm-ui-svg-content svg (lispm-desktop-store--fit (plist-get head :catalog) room small)
                          tx 54 14 grey small)
    (when-let* ((progress (plist-get head :progress)))
      (lispm-desktop-platinum-svg-progress-bar svg tx 72 (min 160 room) progress palette))))

(defun lispm-desktop-store--draw-picture (svg file x y size)
  "Draw the picture FILE on SVG at X, Y, SIZE, (WIDTH . HEIGHT), pixels."
  (lispm-ui-svg-emacs-image
   svg (list 'image :file file :type (if (string-suffix-p ".svg" file) 'svg (image-supported-file-p file)))
   x y (car size) (cdr size)))

(defun lispm-desktop-store--draw-row (palette width top row categories current)
  "Return an SVG of ROW of an item's page, as
`lispm-desktop-store--page-rows' makes it, TOP pixels down the page,
WIDTH pixels wide, in PALETTE: its part of the list of CATEGORIES,
CURRENT highlighted, and what it shows."
  (let* ((height (plist-get row :height))
         (svg (svg-create width height))
         (x (car (lispm-desktop-store--grid width)))
         (text (plist-get palette :text))
         (small 'lispm-ui-small))
    (lispm-ui-svg-fill svg 0 0 width height (plist-get palette :chrome))
    (lispm-desktop-store--draw-categories svg palette categories current (- top))
    ;; A quote's bars, and the band behind code, run on from row to row.
    (dolist (bar (plist-get row :bars))
      (lispm-ui-svg-fill svg (+ bar 4) 0 3 height (lispm-ui-grey palette #xAA)))
    (when-let* ((band (plist-get row :code)))
      (lispm-ui-svg-fill svg (car band) 0 (cdr band) height (lispm-ui-grey palette #xEE)))
    (when-let* ((marker (plist-get row :marker)))
      (lispm-ui-svg-content svg marker (plist-get row :marker-x) 0 height text (plist-get row :face)))
    (cond
     ((plist-get row :head)
      (lispm-desktop-store--draw-head svg palette x width (plist-get row :head)))
     ;; Inset in a well, as Mac OS 9 framed a picture.
     ((plist-get row :banner)
      (pcase-let ((`(,w . ,h) (plist-get row :size)))
        (lispm-ui-svg-fill svg (1- x) 3 (+ w 2) (+ h 2) (lispm-ui-grey palette #xFF))
        (lispm-ui-svg-fill svg (1- x) 3 (1+ w) (1+ h) (lispm-ui-grey palette #x88))
        (lispm-desktop-store--draw-picture svg (plist-get row :banner) x 4 (plist-get row :size))))
     ((plist-get row :picture)
      (lispm-desktop-store--draw-picture svg (plist-get row :picture) (plist-get row :x) 0 (plist-get row :size)))
     ;; Etched, as Mac OS 9's separators were.
     ((plist-get row :rule)
      (let* ((from (or (plist-get row :x) x))
             (end (if (plist-get row :room) (+ from (plist-get row :room) -1) (- width lispm-desktop-store-margin 1))))
        (lispm-ui-svg-row svg from end 6 (lispm-ui-grey palette #x88))
        (lispm-ui-svg-row svg from end 7 (lispm-ui-grey palette #xFF))))
     ((plist-get row :text)
      (lispm-ui-svg-content svg (plist-get row :text) (or (plist-get row :x) x) 0 height text
                            (plist-get row :face)))
     ((plist-get row :label)
      (let* ((label (propertize (plist-get row :label) 'face 'bold))
             (end (+ x (plist-get row :label-end))))
        (lispm-ui-svg-content
         svg label (- end 4 (lispm-ui-text-width label small)) 0 height text small)
        (lispm-ui-svg-content svg (plist-get row :value) (+ end 4) 0 height text small))))
    svg))

(defun lispm-desktop-store--markdown-lines (blocks room dim)
  "Return the lines of a text terminal showing BLOCKS, Markdown's, ROOM
cells wide, DIM the face of what only frames them: a blank line between
blocks, a list's items after their bullets or numbers, a quote's lines
after a bar, code further in, a rule across, an image by its words."
  (let ((lines nil)
        (face 'lispm-ui-list))
    (cl-flet ((add (more) (setq lines (append (reverse more) lines)))
              (prefixed (first then more)
                (seq-map-indexed (lambda (line index) (concat (if (= index 0) first then) line)) more)))
      (dolist (block blocks)
        (when lines
          (push "" lines))
        (pcase block
          (`(heading ,level ,text)
           (add (lispm-desktop-store--wrap
                 (lispm-desktop-store--in-face text (lispm-desktop-markdown-heading-face level)) room face)))
          (`(paragraph ,text)
           (add (lispm-desktop-store--wrap text room face)))
          (`(code ,_ ,text)
           (add (mapcar (lambda (line)
                          (concat "  " (truncate-string-to-width
                                        (propertize line 'face 'lispm-desktop-markdown-code)
                                        (max 1 (- room 2)) nil nil "…")))
                        (split-string text "\n"))))
          (`(blockquote ,inner)
           (let ((bar (propertize "│ " 'face dim)))
             (add (prefixed bar bar (lispm-desktop-store--markdown-lines inner (max 4 (- room 2)) dim)))))
          (`(list ,start ,items)
           (let ((number (or start 1)))
             (dolist (item items)
               (let* ((marker (if start (format "%d. " number) "• "))
                      (more (lispm-desktop-store--markdown-lines
                             item (max 4 (- room (string-width marker))) dim)))
                 (add (prefixed marker (make-string (string-width marker) ?\s)
                                (seq-remove #'string-empty-p more)))
                 (cl-incf number)))))
          (`(rule)
           (push (propertize (make-string room ?─) 'face dim) lines))
          (`(image ,alt ,_)
           (push (propertize (format "[%s]" alt) 'face 'lispm-desktop-markdown-emphasis) lines)))))
    (nreverse lines)))

(defun lispm-desktop-store--hits (line hit)
  "Return LINE, a link's words where they stand saying they are, (link
. URL), and the rest HIT, for the mouse."
  (let ((line (copy-sequence line)) (at 0))
    (while (< at (length line))
      (let ((end (next-single-property-change at 'lispm-desktop-markdown-link line (length line)))
            (url (get-text-property at 'lispm-desktop-markdown-link line)))
        (put-text-property at end 'lispm-desktop-store-hit (if url (cons 'link url) hit) line)
        (setq at end)))
    line))

(defun lispm-desktop-store--insert-text-page (width height)
  "Insert the page of the item selected on a text terminal, as text WIDTH
cells wide and as many lines as a page of the grid takes in HEIGHT
lines, the categories still at its left: its icon, name, subtitle and
catalog, how far it is installed, a rule, what it lacks and its
introduction, or its description where it has none, the skills it gives
agents, and its information a field a line; in pages of that many lines,
the one
`lispm-desktop-store--page-number' says."
  (let* ((id lispm-desktop-store--selected)
         (props (cdr (assq id (lispm-desktop-store-items))))
         (head (lispm-desktop-store--head id))
         (categories (lispm-desktop-store--categories))
         (room (max 10 (- width lispm-desktop-store-text-categories-width 5)))
         (dim `(:foreground ,(lispm-ui-color :muted)))
         (fields (lispm-desktop-store--fields id))
         (label-width (apply #'max 0 (mapcar (lambda (field) (string-width (car field))) fields)))
         (about (lispm-desktop-store--about props))
         (notes (string-trim (concat (lispm-desktop-store--failure id) (lispm-desktop-store--notes props))))
         ;; The head: the icon, its name, subtitle, catalog and how far
         ;; it is installed beside it.
         (picture-size (lispm-ui-text-size lispm-desktop-store-text-icon-size))
         (picture (or (lispm-desktop-tty-images-blank 'head (plist-get head :icon) nil
                                                      (car picture-size) (cdr picture-size))
                      (lispm-ui-icon-picture (plist-get head :icon) lispm-desktop-store-text-icon-size
                                             nil (lispm-ui-color :chrome))
                      (list (substring-no-properties (lispm-ui-icon (plist-get head :icon))))))
         (picture-width (apply #'max (mapcar #'string-width picture)))
         (beside `(,(propertize (plist-get head :name) 'face '(:weight bold))
                   ,(propertize (or (plist-get head :subtitle) "") 'face dim)
                   ,(propertize (plist-get head :catalog) 'face dim)
                   ,@(when-let* ((progress (plist-get head :progress)))
                       (list (lispm-desktop-store--text-progress progress)))))
         (lines `(,@(mapcar (lambda (index)
                              (concat (or (nth index picture) (make-string picture-width ?\s))
                                      "  " (or (nth index beside) "")))
                            (number-sequence 0 (1- (max (length picture) (length beside)))))
                  ,(propertize (make-string room ?─) 'face dim)
                  ,@(if (not about)
                        (lispm-desktop-store--wrap (concat (lispm-desktop-store--failure id)
                                                           (lispm-desktop-store--description props))
                                                   room 'lispm-ui-list)
                      (append (unless (string-empty-p notes)
                                (append (lispm-desktop-store--wrap notes room 'lispm-ui-list)
                                        (list "")))
                              (lispm-desktop-store--markdown-lines about room dim)))
                  ,@(when-let* ((skills (lispm-desktop-store--skill-lines id)))
                      (cons "" (mapcan (lambda (line) (lispm-desktop-store--wrap line room 'lispm-ui-list))
                                       skills)))
                  ""
                  ,(propertize (lispm-desktop-tr "Information") 'face (lispm-desktop-markdown-heading-face 2))
                  ,@(mapcar (pcase-lambda (`(,label ,value))
                              (concat (propertize (string-pad label label-width nil t) 'face 'bold)
                                      " " value))
                            fields)))
         (size (lispm-desktop-store--page-lines height (length categories) lispm-desktop-store--rows-height))
         (lines (lispm-desktop-store--page-of-pages (lispm-desktop-store--text-pages lines size))))
    (dotimes (index size)
      (let ((start (point)))
        (insert (lispm-desktop-store--text-category (nth index categories))
                (lispm-desktop-store--hits (truncate-string-to-width (or (nth index lines) "") room nil nil "…")
                                           (cons 'item id)))
        (add-text-properties start (point) (list 'lispm-desktop-store-top index
                                                 'keymap lispm-desktop-store-page-map
                                                 'pointer 'arrow))
        (insert "\n")))))

(defun lispm-desktop-store--insert-page (width height)
  "Insert the page of the item selected, the window WIDTH by HEIGHT pixels,
the categories still at its left: a row each, drawn as one image; on a
text terminal as text, see `lispm-desktop-store--insert-text-page'."
  (if (lispm-desktop-tty-p)
      (lispm-desktop-store--insert-text-page width height)
    (lispm-desktop-store--insert-image-page width height)))

(defun lispm-desktop-store--insert-image-page (width height)
  "Insert the page of the item selected as images, the window WIDTH by
HEIGHT pixels, see `lispm-desktop-store--insert-page': of its pages, the
one `lispm-desktop-store--page-number' says."
  (let ((categories (lispm-desktop-store--categories))
        (current (lispm-desktop-store--current-category))
        (top 0))
    (dolist (row (lispm-desktop-store--page-of-pages
                  (lispm-desktop-store--item-pages lispm-desktop-store--selected width height
                                                   (length categories))))
      (let* ((at top)
             (image (copy-sequence
                     (lispm-ui-image
                      (list 'store-row width at categories current (lispm-desktop-store--row-key row))
                      (lambda ()
                        (lispm-desktop-store--draw-row lispm-ui-current-palette width at
                                                       row categories current))))))
        ;; A row is as tall as its image, though shorter than a line of
        ;; text, as a picture tiled: its pages end where the grid's would.
        (plist-put (cdr image) :ascent 100)
        (insert (propertize " " 'display image
                            'lispm-desktop-store-top at
                            'lispm-desktop-store-row row
                            'keymap lispm-desktop-store-page-map
                            'pointer 'arrow)
                (propertize "\n" 'line-height t)))
      (setq top (+ top (plist-get row :height))))))

(defun lispm-desktop-store--row-key (row)
  "Return what tells ROW of an item's page apart from other rows, for
memoizing its image: its words with their faces, which `equal' alone
ignores."
  (mapcar (lambda (value)
            (if (stringp value) (cons (substring-no-properties value) (object-intervals value)) value))
          row))

(provide 'lispm-desktop-store-details)
;;; lispm-desktop-store-details.el ends here
