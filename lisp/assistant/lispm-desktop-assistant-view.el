;;; lispm-desktop-assistant-view.el --- Setup Assistant questions and drawing  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Describe the choices and lay out and draw each Setup Assistant page.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-desktop-core)
(require 'lispm-desktop-platinum)
(require 'lispm-ui-modal)
(require 'lispm-desktop-i18n)

(defun lispm-desktop-assistant--theme-choices ()
  "Return the choices of the `lispm-desktop-theme' question from
`lispm-desktop-themes': those with an `:assistant' specification, sorted by
`:order', with their words in the language LispM speaks."
  (mapcar (pcase-lambda (`(,theme . ,assistant))
            (let ((label (plist-get assistant :label))
                  (text (plist-get assistant :text)))
              (list theme
                    :key (plist-get assistant :key)
                    :label (and label (lispm-desktop-tr label))
                    :text (and text (lispm-desktop-tr text))
                    :preview (or (plist-get assistant :preview) theme))))
          (sort (seq-keep (pcase-lambda (`(,theme . ,props))
                            (when-let* ((assistant (plist-get props :assistant)))
                              (cons theme assistant)))
                          lispm-desktop-themes)
                (lambda (a b)
                  (< (or (plist-get (cdr a) :order) 99)
                     (or (plist-get (cdr b) :order) 99))))))

(defconst lispm-desktop-assistant-questions
  `((lispm-desktop-editing-style
     :title ,(lispm-desktop-tr-noop "How do you edit text?")
     :detail ,(lispm-desktop-tr-noop "Choose the keys your fingers know.  Control Panels, on the desktop, changes this later.")
     :icon "keyboard-32"
     :choices ((emacs :key ?e :label ,(lispm-desktop-tr-noop "Emacs keys")
                      :text ,(lispm-desktop-tr-noop "C-x C-s saves and C-g cancels, everywhere.  The one to choose if you know neither."))
               (vim :key ?v :label ,(lispm-desktop-tr-noop "Vim keys")
                    :text ,(lispm-desktop-tr-noop "Evil in files, SPC as the leader key; Emacs keys in terminals, agents and lists."))))
    (lispm-desktop-theme
     :title ,(lispm-desktop-tr-noop "Which system do you know?")
     :detail ,(lispm-desktop-tr-noop "Control Panels, on the desktop, changes this later too.")
     :icon "appearance-32"
     :choices lispm-desktop-assistant--theme-choices))
  "The first start's questions, in the order asked: (VARIABLE . PROPERTIES).
:title is the question, :detail a line or two under it, :icon the name
of its large icon in icons/os9.  :choices are (VALUE . PROPERTIES), the
first of them taken by a start that asks nothing, or a function
returning them: :key is the letter choosing it, :label and :text what
its button says, :preview a key of `lispm-desktop-assistant--previews',
the appearance its button pictures.  The words are in English,
translated when shown; a function's choices come translated.  A
question that is :live takes its choice at once, so the next pages show
it.")

(defconst lispm-desktop-assistant-language-question
  `(lispm-desktop-language
    :title ,(lispm-desktop-tr-noop "Which language?")
    :detail ,(lispm-desktop-tr-noop "Choose the language LispM speaks.  Control Panels, on the desktop, changes this later.")
    :icon "language-32"
    :choices lispm-desktop-assistant--language-choices
    :live t)
  "The first start's question of the language LispM speaks, asked before
`lispm-desktop-assistant-questions' when they are asked and the
language is not chosen yet.")

(defun lispm-desktop-assistant--language-choices ()
  "Return the choices of `lispm-desktop-assistant-language-question': the
computer's language, then each of `lispm-desktop-languages' named in
itself, chosen by the digits 1 to 8."
  (cons (list nil :key ?1 :label (lispm-desktop-tr "The computer's language")
              :text (lispm-desktop-language-name (lispm-desktop-system-language)))
        (seq-map-indexed (pcase-lambda (`(,language ,english) index)
                           (let ((name (lispm-desktop-language-name language)))
                             (list language :key (+ ?2 index) :label name
                                   :text (let ((translated (lispm-desktop-tr english)))
                                           (unless (equal translated name) translated)))))
                         lispm-desktop-languages)))

(defvar lispm-desktop-assistant--previews
  (seq-keep (pcase-lambda (`(,theme . ,props))
              (when-let* ((preview (plist-get props :preview)))
                (cons theme preview)))
            lispm-desktop-themes)
  "What the appearances' pictures are drawn in, by appearance, initialized
from `lispm-desktop-themes'.
:colors are the theme's background, text, dimmed text and accent, which
the chrome's palette is derived from, see
`lispm-ui-derive-palette': written out, since at the first
start Dracula's package may not be installed yet.  Without them the
picture takes the page's own palette, Platinum's.  :code colours the
lines of the picture's document: keywords, names, strings, comments,
text.")

(defconst lispm-desktop-assistant-buffer-name " *LispM Setup Assistant*"
  "Name of the buffer the assistant's page is shown in.")

(defconst lispm-desktop-assistant-width 560
  "Width in pixels of the assistant's window, its frame and shadow included.")

(defconst lispm-desktop-assistant-height 344
  "Minimum height of the assistant's window, its frame and shadow included.")

(defconst lispm-desktop-assistant-card-height 150
  "Minimum height in pixels of the area for choices.")

(defvar lispm-desktop-assistant--window nil
  "The window the assistant's page fills, while it is shown.")

(defvar lispm-desktop-assistant--shown nil
  "What the page shows now: its size, page, focus and pressed button.")

(defvar lispm-desktop-assistant--last-page nil
  "The page shown last, which `lispm-desktop-assistant-report' adds to.")

(defun lispm-desktop-assistant--choices (question)
  "Return QUESTION's choices, (VALUE . PROPERTIES), as the page shows them:
their words in the language LispM speaks."
  (let ((choices (plist-get (cdr question) :choices)))
    (if (functionp choices)
        (funcall choices)
      (mapcar (pcase-lambda (`(,value . ,properties))
                (let ((properties (copy-sequence properties)))
                  (dolist (property '(:label :text))
                    (when-let* ((text (plist-get properties property)))
                      (setq properties (plist-put properties property (lispm-desktop-tr text)))))
                  (cons value properties)))
              choices))))

(defun lispm-desktop-assistant-default (question)
  "Return the value QUESTION takes when nothing is asked: its first choice's."
  (car (car (lispm-desktop-assistant--choices question))))

;;;; Pages

(defun lispm-desktop-assistant--page (question index count)
  "Return the page asking QUESTION, the INDEXth of COUNT questions.
A page is a plist: QUESTION's properties, its words in the language
LispM speaks, and :step, saying how far along it is, and :back, non-nil
when there is a question to go back to."
  (let ((properties (cdr question)))
    (append (list :step (lispm-desktop-tr "Step %d of %d" (1+ index) count) :back (> index 0)
                  :title (lispm-desktop-tr (plist-get properties :title))
                  :detail (lispm-desktop-tr (plist-get properties :detail))
                  :choices (lispm-desktop-assistant--choices question))
            properties)))

(defun lispm-desktop-assistant--choice-label (question value)
  "Return the label of QUESTION's choice of VALUE."
  (plist-get (alist-get value (lispm-desktop-assistant--choices question)) :label))

(defun lispm-desktop-assistant--done-page (questions answers)
  "Return the page shown while LispM is set up after QUESTIONS were asked.
ANSWERS are the choices made, or nil when the questions were put off."
  (let ((chosen (mapconcat (lambda (question)
                             (lispm-desktop-assistant--choice-label
                              question (alist-get (car question) answers
                                                  (lispm-desktop-assistant-default question))))
                           questions ", ")))
    (list :title (lispm-desktop-tr "Setting LispM up…")
          :detail (if answers
                      (lispm-desktop-tr "%s.  This takes a moment." chosen)
                    (lispm-desktop-tr "%s for now; LispM asks again at the next start." chosen))
          :picture t)))

;;;; Layout

(defun lispm-desktop-assistant--block (w properties)
  "Measure a full-size choice of width W, including every translated line.
Return its required height, preview and dimensions, label and detail lines."
  (let* ((key (plist-get properties :preview))
         (preview (and key (or (lispm-desktop-theme-get :preview key)
                               (alist-get key lispm-desktop-assistant--previews))))
         (pw (min 120 (max 72 (- w 76))))
         (ph (min 64 (max 50 (/ (* pw 8) 15))))
         (labels (lispm-desktop-core--ui-alert-wrap
                  (plist-get properties :label) (- w 16) 'lispm-ui-title))
         (lines (lispm-desktop-core--ui-alert-wrap
                 (or (plist-get properties :text) "") (- w 24) 'lispm-ui-list)))
    (list (+ (if preview (+ ph 10) 0) (* 20 (length labels)) 4 (* 16 (length lines)))
          preview pw ph labels lines)))

(defun lispm-desktop-assistant--layout (width height page)
  "Return where PAGE's parts go on a page WIDTH by HEIGHT pixels.
Rectangles are in SVG coordinates.  On a small display the
:viewport maps them to the centred image for mouse input.
The value includes rectangles, each (X Y WIDTH HEIGHT): the
:window, its frame and shadow included, in the middle; :content, the
platinum inside its title bar and frame; :cards, a rectangle for each of
PAGE's choices, side by side under the question, or, for more than
three, in two columns of smaller buttons, row after row; and :back, the
Go Back button at the bottom right, when PAGE goes back."
  (let ((lispm-desktop-look 'platinum)
        (lispm-ui-look 'platinum))
    (pcase-let* ((w lispm-desktop-assistant-width)
                 (x (max 0 (/ (- width w) 2)))
                 ;; Inside the frame's band and black line, under the title
                 ;; bar, as `lispm-desktop-platinum-draw-window-frame' draws them.
                 (`(,left ,top ,right ,bottom) (lispm-desktop-platinum-frame-margins))
                 (cx (+ x left))
                 (cw (- w left right))
                 (margin 20)
                 (choices (plist-get page :choices))
                 (count (length choices))
                 (columns (if (> count 3) 2 count))
                 (rows (if (> columns 0) (/ (+ count columns -1) columns) 0))
                 (raw-width (if (> count 0) (/ (- cw (* 2 margin) (* 16 (1- columns))) columns) 0))
                 (card-width (if (and (> columns 1)
                                      (/= (% (- cw (* 2 margin) (* columns raw-width)) (1- columns)) 0))
                                 (1+ raw-width)
                               raw-width))
                 (blocks (when (= rows 1)
                           (mapcar (lambda (choice)
                                     (lispm-desktop-assistant--block card-width (cdr choice)))
                                   choices)))
                 (area (max lispm-desktop-assistant-card-height
                            (+ 16 (apply #'max 0 (mapcar #'car blocks)))))
                 (card-height (if (> rows 1) (/ (- area (* 6 (1- rows))) rows) area))
                 (hints (when choices
                          (lispm-desktop-assistant--hint-lines page (- cw (* 2 margin)))))
                 ;; Give wrapped captions and keyboard hints room above the footer.
                 (h (+ lispm-desktop-assistant-height (- area lispm-desktop-assistant-card-height)
                       (* 16 (max 0 (1- (length hints))))))
                 (y (max 0 (/ (- height h) 2)))
                 (cy (+ y top lispm-ui-title-bar-height))
                 (ch (- h top bottom lispm-ui-title-bar-height))
                 ;; The pixels left over widen the gaps, so both margins match.
                 (gap (if (> columns 1) (/ (- cw (* 2 margin) (* columns card-width)) (1- columns)) 0))
                 (back-width (lispm-ui-push-button-width (lispm-desktop-tr "Go Back"))))
      (list :viewport (lispm-desktop-platinum-page-viewport width height w h)
            :window (list x y w h)
            :content (list cx cy cw ch)
            :blocks blocks :hints hints :hint-top (+ cy 92 area 10)
            :cards (mapcar (lambda (index)
                             (list (+ cx margin (* (% index columns) (+ card-width gap)))
                                   (+ cy 92 (* (/ index columns) (+ card-height 6)))
                                   card-width card-height))
                           (number-sequence 0 (1- count)))
            :back (and (plist-get page :back)
                       (list (- (+ cx cw) margin back-width)
                             (- (+ cy ch) 14 lispm-ui-button-height)
                             back-width lispm-ui-button-height))))))

(defun lispm-desktop-assistant--target-at (layout x y)
  "Return what the page of LAYOUT has at X, Y: a choice's index, `back' or nil."
  (when-let* ((point (lispm-desktop-platinum-page-point (plist-get layout :viewport) x y)))
    (lispm-ui-modal-hit (append (seq-map-indexed (lambda (card index) (cons index card))
                                                 (plist-get layout :cards))
                                (list (cons 'back (plist-get layout :back))))
                        (car point) (cdr point))))

;;;; Drawing

(defun lispm-desktop-assistant--draw-preview (svg x y width height palette code)
  "Draw on SVG at X, Y a picture WIDTH by HEIGHT pixels of LispM in PALETTE:
its desktop under the menu bar, and a window over it showing a document
whose lines are coloured CODE, a list of colours."
  (let* ((outline (plist-get palette :outline))
         (win3 (plist-get palette :win3))
         (genera (plist-get palette :genera))
         (no-menubar (or win3 genera))
         (grey (lambda (level) (lispm-ui-grey palette level))))
    (cl-flet ((fill (left top w h color) (lispm-ui-svg-fill svg left top w h color)))
      ;; The screen, outlined.
      (fill (1- x) (1- y) (+ width 2) (+ height 2) outline)
      (fill x y width height (plist-get palette :desktop))
      ;; The menu bar on Mac OS 9; Windows 3.1 and Genera have none at the top.
      (unless no-menubar
        (fill x y width 6 (plist-get palette :chrome))
        (fill x (+ y 6) width 1 outline))
      ;; Open Genera has no desktop: the full screen is Dynamic Lisp Listener 1
      ;; with a double-rule frame, left 1-bit scroll bar, inverse-video Mouse
      ;; Documentation Line, and white Who-Line.
      (if genera
          (let ((pane-h (- height 8)))
            (fill x y width pane-h outline)
            (fill (+ x 2) (+ y 2) (- width 4) (- pane-h 4) (plist-get palette :content))
            ;; Left 1-bit vertical scroll bar.
            (fill (+ x 5) (+ y 5) 3 (- pane-h 12) outline)
            (fill (+ x 6) (+ y 6) 1 (- pane-h 14) (plist-get palette :content))
            ;; Centered Symbolics Open Genera 2.0 herald and listener lines.
            (fill (+ x (/ (- width 44) 2)) (+ y 7) 44 3 outline)
            (fill (+ x (/ (- width 64) 2)) (+ y 13) 64 2 (nth 2 code))
            (fill (+ x 12) (+ y 21) (- width 24) 1 outline)
            (seq-do-indexed
             (pcase-lambda (`(,indent ,length ,color) index)
               (when-let* ((ink (nth color code)))
                 (fill (+ x 12 indent) (+ y 25 (* 5 index)) (min length (- width 20 indent)) 2 ink)))
             '((0 36 0) (0 52 2) (0 44 1) (0 18 0)))
            ;; Bottom 2-line inverse-video black Mouse Documentation Line + white Who-Line.
            (fill x (- (+ y height) 7) width 4 outline)
            (fill x (- (+ y height) 3) width 3 (plist-get palette :content)))
        ;; A window over the desktop: on Windows 3.1, a navy caption with
        ;; control-menu and sizing boxes; on Mac OS 9, a striped title bar
        ;; casting its shadow.
        (let ((left (+ x 12)) (top (+ y (if no-menubar 6 13))) (w (- width 30)) (h (- height (if win3 15 19))))
          (unless no-menubar
            (fill (1+ left) (1+ top) w h outline))
          (fill left top w h outline)
          (cond
           (win3
            (fill (1+ left) (1+ top) (- w 2) 7 (plist-get palette :title))
            (fill (1+ left) (1+ top) 7 7 (plist-get palette :chrome))
            (fill (+ left 3) (+ top 4) 3 1 outline)
            (fill (- (+ left w) 15) (1+ top) 14 7 (plist-get palette :chrome))
            (fill (- (+ left w) 8) (1+ top) 1 7 outline))
           (t
            (fill (1+ left) (1+ top) (- w 2) 7 (funcall grey #xCC))
            (dolist (row '(2 4 6))
              (fill (+ left 4) (+ top row) (- w 8) 1 (funcall grey #xFF)))))
          (fill (1+ left) (+ top 8) (- w 2) 1 outline)
          (fill (1+ left) (+ top 9) (- w 2) (- h 10) (plist-get palette :content))
          ;; The document: a definition and its body, a comment, more code.
          (seq-do-indexed
           (pcase-lambda (`(,indent ,length ,color) index)
             (when-let* ((ink (nth color code)))
               (fill (+ left 5 indent) (+ top 13 (* 5 index)) (min length (- w 10 indent)) 2 ink)))
           '((0 14 0) (0 28 1) (6 40 2) (6 22 4) (0 46 3) (6 30 0))))))))

(defun lispm-desktop-assistant--draw-row-card (svg ink rect properties cap)
  "Draw on SVG, in INK, the words of a small button filling RECT, of
PROPERTIES as a choice has them: its label at the left, its text dimmed
before the key cap, CAP pixels wide, at the right."
  (pcase-let* ((`(,x ,y ,w ,h) rect)
               (label (plist-get properties :label))
               (text (plist-get properties :text))
               (room (- w 12 cap 16 (lispm-ui-text-width label 'lispm-ui-title))))
    (lispm-ui-svg-content svg label (+ x 12) (+ y (/ (- h 20) 2)) 20 ink
                                          'lispm-ui-title)
    (when (and text (> room 40))
      (let ((text (lispm-desktop-platinum-fit (propertize text 'face 'lispm-ui-list) (- room 8))))
        (lispm-ui-svg-content
         svg text (- (+ x w) cap 16 (lispm-ui-text-width text 'lispm-ui-list))
         (+ y (/ (- h 16) 2)) 16 ink 'lispm-ui-list)))))

(defun lispm-desktop-assistant--draw-card (svg palette rect choice state focused block)
  "Draw on SVG the button of CHOICE, (VALUE . PROPERTIES), filling RECT.
It is a bevel button in PALETTE, in STATE as
`lispm-ui-draw-bevel-button' takes it, ringed when
FOCUSED.  BLOCK holds the measured content for a full-size card, nil
for a short row.  It holds the picture of CHOICE's appearance, if any, its label
and its text, and its key as a key cap in its top right corner; a button
too short for that, one of a column, holds its label and text on one
line, the key cap at its right."
  (pcase-let* ((`(,x ,y ,w ,h) rect)
               (properties (cdr choice))
               (ink (plist-get (lispm-ui-bevel-button-colors palette state) :label))
               (row (null block))
               (cap 20))
    (when focused
      (lispm-ui-svg-focus-ring svg x y w h 1 palette))
    (lispm-ui-svg-embed
     svg (lispm-ui-draw-bevel-button palette w h :state state) x y w h)
    (if row
        (lispm-desktop-assistant--draw-row-card svg ink rect properties cap)
      (lispm-desktop-assistant--draw-block-card svg palette ink rect block))
    (lispm-ui-svg-embed
     svg (lispm-ui-draw-bevel-button
          palette cap cap :label (upcase (char-to-string (plist-get properties :key)))
          :face 'lispm-ui-title)
     (- (+ x w) cap 8) (if row (+ y (/ (- h cap) 2)) (+ y 8)) cap cap)))

(defun lispm-desktop-assistant--center (svg line x top height ink face)
  "Centre LINE at X on SVG in INK and FACE, in HEIGHT pixels below TOP.
Let SVG centre each line.  The SVG font can differ from Emacs's font."
  (let* ((font (lispm-ui-svg-font face))
         (baseline (+ top (round (/ (+ height (* 0.7 (plist-get font :size))) 2)))))
    (lispm-ui-svg-label svg line x baseline ink font)))

(defun lispm-desktop-assistant--draw-block-card (svg palette ink rect block)
  "Draw the measured BLOCK in RECT on SVG with PALETTE and text INK."
  (pcase-let* ((`(,x ,y ,w ,h) rect)
               (`(,height ,preview ,pw ,ph ,labels ,lines) block)
               (top (+ y (/ (- h height) 2))))
    (when preview
      (let* ((base (if-let* ((colors (plist-get preview :colors)))
                       (apply #'lispm-ui-derive-palette colors)
                     palette))
             (picture (append (plist-get preview :palette) base)))
        (lispm-desktop-assistant--draw-preview svg (+ x (/ (- w pw) 2)) top pw ph picture
                                               (plist-get preview :code)))
      (setq top (+ top ph 10)))
    (dolist (line labels)
      (lispm-desktop-assistant--center svg line (+ x (/ w 2)) top 20 ink 'lispm-ui-title)
      (setq top (+ top 20)))
    (setq top (+ top 4))
    (dolist (line lines)
      (lispm-desktop-assistant--center svg line (+ x (/ w 2)) top 16 ink 'lispm-ui-list)
      (setq top (+ top 16)))))

(defun lispm-desktop-assistant--hint (page)
  "Return the line telling how PAGE's choices are made."
  (let ((keys (mapcar (lambda (choice) (upcase (char-to-string (plist-get (cdr choice) :key))))
                      (plist-get page :choices))))
    (concat (if (> (length keys) 3)
                (lispm-desktop-tr "Press %s to %s, or click one." (car keys) (car (last keys)))
              (lispm-desktop-tr "Press %s, or click one." (string-join keys (lispm-desktop-tr " or "))))
            "  "
            (if (plist-get page :back)
                (lispm-desktop-tr "Tab moves, Return chooses, DEL goes back, Esc decides later.")
              (lispm-desktop-tr "Tab moves, Return chooses, Esc decides later.")))))

(defun lispm-desktop-assistant--hint-lines (page width)
  "Wrap PAGE's hint to WIDTH, preferring the break between instructions."
  (let* ((hint (lispm-desktop-assistant--hint page))
         (parts (split-string hint "  " t))
         (fits (lambda (s) (<= (lispm-ui-text-width s 'lispm-ui-small) width))))
    (cond ((funcall fits hint) (list hint))
          ((seq-every-p fits parts) parts)
          (t (lispm-desktop-core--ui-alert-wrap hint width 'lispm-ui-small)))))

(defun lispm-desktop-assistant--draw-progress (svg cx cy cw ch page text)
  "Draw the setup progress bar and status messages of PAGE into SVG."
  (let* ((size 96)
         (top (+ cy 90))
         (bar-x (+ cx 32))
         (bar-y (- (+ cy ch) 94))
         (bar-width (- cw 64))
         (done (or (plist-get page :progress) 0))
         (sub (or (plist-get page :subprogress) 0.0))
         (total (max 1 (or (plist-get page :total) 1)))
         (effective (min (float total) (+ (float done) (if (< done total) sub 0.0)))))
    (svg-embed svg (lispm-ui-icon-file 'lambda)
               "image/png" nil :x (+ cx (/ (- cw size) 2)) :y top :width size :height size)
    (svg-rectangle svg bar-x bar-y bar-width 18 :fill "#ffffff" :stroke "#222222")
    (when (> effective 0)
      (svg-rectangle svg (+ bar-x 2) (+ bar-y 2)
                     (max 1 (round (/ (* (- bar-width 4) effective) (float total))))
                     14 :fill "#306ba4"))
    (lispm-ui-svg-content svg (format "%d / %d" done total)
                          bar-x (+ bar-y 22) 16 text 'lispm-ui-small)
    (when-let* ((status (plist-get page :status)))
      (lispm-ui-svg-content svg (lispm-desktop-platinum-fit (propertize status 'face 'lispm-ui-list) (- bar-width 10))
                            bar-x (+ bar-y 40) 16 text 'lispm-ui-list))
    (when-let* ((message (plist-get page :message)))
      (lispm-ui-svg-content svg (lispm-desktop-platinum-fit (propertize message 'face 'lispm-ui-small) (- bar-width 10))
                            bar-x (+ bar-y 59) 16 text 'lispm-ui-small))))

(defun lispm-desktop-assistant-draw (palette width height page focused pressed)
  "Return an SVG WIDTH by HEIGHT pixels of the assistant showing PAGE.
It is drawn in PALETTE as a Mac OS 9 window in the middle of the desktop,
titled Welcome to LispM: PAGE's icon and question at the top left, its
choices as buttons under them, the one whose index is FOCUSED ringed
and the one PRESSED, an index or `back', held down; under the buttons
how to choose, then how far along the questions are and Go Back.  A
page with a :picture shows LispM's λ instead of choices, and its
:status under it."
  (pcase-let* ((lispm-desktop-look 'platinum)
               (lispm-ui-look 'platinum)
               (layout (lispm-desktop-assistant--layout width height page))
               (`(,canvas-w ,canvas-h) (plist-get (plist-get layout :viewport) :canvas))
               (svg (svg-create width height :viewBox (format "0 0 %d %d" canvas-w canvas-h)))
               (text (plist-get palette :text))
               (title (propertize (lispm-desktop-tr "Welcome to LispM") 'face 'lispm-ui-title)))
    (lispm-ui-svg-fill svg 0 0 canvas-w canvas-h (plist-get palette :desktop))
    (pcase-let ((`(,x ,y ,w ,h) (plist-get layout :window))
                (`(,cx ,cy ,cw ,ch) (plist-get layout :content)))
      (lispm-ui-svg-embed
       svg (lispm-desktop-platinum-draw-window-frame palette w h :active t) x y w h)
      (let ((bar (lispm-ui-title-layout
                  cw (lispm-ui-text-width title 'lispm-ui-title)
                  '(nil nil nil))))
        (lispm-ui-svg-embed
         svg (lispm-ui-draw-title-part
              palette cw :active t :ridges (plist-get bar :ridges)
              :label (lispm-desktop-platinum-fit title (plist-get bar :title))
              :label-x (plist-get bar :label-x))
         cx (1+ y) cw lispm-ui-title-bar-height))
      (lispm-ui-svg-fill svg cx cy cw ch (lispm-ui-grey palette #xDD))
      ;; The icon, the question and what it is about.
      (if (plist-get page :picture)
          (svg-embed svg (lispm-ui-icon-file 'lambda)
                     "image/png" nil :x (+ cx 20) :y (+ cy 18) :width 32 :height 32)
        (lispm-ui-svg-icon
         svg (lispm-ui-icon-file (plist-get page :icon))
         (+ cx 20) (+ cy 18) 32))
      (let ((heading (propertize (plist-get page :title) 'face '(:height 1.4)))
            (top (+ cy 42)))
        (lispm-ui-svg-content svg heading (+ cx 68) (+ cy 14) 26 text
                                              'lispm-ui-title)
        (dolist (line (lispm-desktop-core--ui-alert-wrap (plist-get page :detail) (- cw 88)
                                                         'lispm-ui-list))
          (lispm-ui-svg-content svg line (+ cx 68) top 16 text 'lispm-ui-list)
          (setq top (+ top 16))))
      (if (plist-get page :picture)
          ;; Leave room below the logo for the setup progress and messages.
          (lispm-desktop-assistant--draw-progress svg cx cy cw ch page text)
        (seq-mapn (lambda (choice rect index)
                    (lispm-desktop-assistant--draw-card svg palette rect choice
                                                        (and (eql pressed index) 'pressed)
                                                        (eql focused index)
                                                        (nth index (plist-get layout :blocks))))
                  (plist-get page :choices) (plist-get layout :cards)
                  (number-sequence 0 (1- (length (plist-get page :choices)))))
        (let ((top (plist-get layout :hint-top)))
          (dolist (hint (plist-get layout :hints))
            (lispm-desktop-assistant--center
             svg hint (+ cx (/ cw 2)) top 16 (lispm-ui-grey palette #x55) 'lispm-ui-small)
            (setq top (+ top 16))))
        (lispm-ui-svg-content
         svg (plist-get page :step) (+ cx 20) (- (+ cy ch) 14 lispm-ui-button-height)
         lispm-ui-button-height text 'lispm-ui-list)
        (pcase (plist-get layout :back)
          (`(,bx ,by ,bw ,_)
           (lispm-ui-svg-push-button svg bx by palette (lispm-desktop-tr "Go Back") bw
                                                     :state (and (eq pressed 'back) 'pressed))))))
    svg))

(provide 'lispm-desktop-assistant-view)
;;; lispm-desktop-assistant-view.el ends here
