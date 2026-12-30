;;; lispm-desktop-app-yeetube-sheet.el --- Yeetube search and save sheets  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Read answers in a sheet over the Yeetube window.

;;; Code:

(require 'subr-x)
(require 'svg)
(require 'lispm-desktop-app-ui)
(require 'lispm-desktop-app-yeetube-page)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-app-yeetube-player "app-yeetube/lispm-desktop-app-yeetube-player")

(declare-function yeetube-save-video "yeetube" (arg))

;;;; Asking over the window
;;
;; Yeetube asks in the minibuffer, which is the desktop's, along the
;; screen's bottom, far from its window.  Asked from its window, what to
;; search is asked in the masthead's search box, its field opening in
;; it; its other questions in a dialog dropping from under the masthead,
;; the question, Cancel and the button answering it over a field, as
;; YouTube's dialogs.  Each field is the minibuffer of a frame of its
;; own, as lispm-desktop-coherence.el gives the windows out theirs, so
;; typing, input methods, history and completion work as anywhere; it
;; takes no focus, keys typed in Yeetube's window going to it while it
;; asks.

(defconst lispm-desktop-app-yeetube-questions
  `((yeetube-read-query ,(lispm-desktop-tr-noop "Search YouTube for:") ,(lispm-desktop-tr-noop "Search") search)
    (yeetube--read-channel-id ,(lispm-desktop-tr-noop "Show the videos of the channel:")
                              ,(lispm-desktop-tr-noop "Show"))
    (yeetube-save-video ,(lispm-desktop-tr-noop "Save the video to watch later as:") ,(lispm-desktop-tr-noop "Save"))
    (yeetube-play-saved-video ,(lispm-desktop-tr-noop "Play the saved video:") ,(lispm-desktop-tr-noop "Play"))
    (yeetube-replay ,(lispm-desktop-tr-noop "Play again:") ,(lispm-desktop-tr-noop "Play"))
    (yeetube-remove-saved-video ,(lispm-desktop-tr-noop "Remove the saved video:") ,(lispm-desktop-tr-noop "Remove"))
    (yeetube-set-results-limit ,(lispm-desktop-tr-noop "List this many results:") ,(lispm-desktop-tr-noop "OK"))
    (yeetube--read-video-quality ,(lispm-desktop-tr-noop "Play videos at this height:") ,(lispm-desktop-tr-noop "OK"))
    (yeetube-set-download-directory ,(lispm-desktop-tr-noop "Download into the folder:")
                                    ,(lispm-desktop-tr-noop "OK"))
    (yeetube--read-audio-format ,(lispm-desktop-tr-noop "Download the sound alone, as:")
                                ,(lispm-desktop-tr-noop "OK")))
  "Yeetube's functions asking questions, as (FUNCTION QUESTION BUTTON
STYLE): from Yeetube's window each asks in its dialog, QUESTION over the
field, BUTTON answering it, both in English, translated where shown; or,
STYLE `search', in the search box.")

(defvar lispm-desktop-app-yeetube--sheet nil
  "The frame of Yeetube's dialog, its field its minibuffer.")

(defvar lispm-desktop-app-yeetube--search-field nil
  "The frame of the field of the masthead's search box, a minibuffer.")

(defvar lispm-desktop-app-yeetube--asking nil
  "What Yeetube asks while it asks: (QUESTION BUTTON FRAME WINDOW STYLE),
FRAME the dialog's or the search box's, WINDOW Yeetube's, over which it
asks.")

(defconst lispm-desktop-app-yeetube--sheet-buffer-name " *Yeetube Sheet*"
  "Name of the buffer of the line over the field of Yeetube's dialog.")

(defconst lispm-desktop-app-yeetube-sheet-width 520
  "Width in pixels of Yeetube's dialog, where its window has room.")

(defun lispm-desktop-app-yeetube-sheet-answer ()
  "Answer the question asked with what its field holds, as Return does there."
  (interactive)
  (when-let* ((field (active-minibuffer-window)))
    (with-selected-window field
      (call-interactively (key-binding (kbd "RET"))))))

(defun lispm-desktop-app-yeetube-sheet-cancel ()
  "Take back the question asked, as C-g does."
  (interactive)
  (when-let* ((field (active-minibuffer-window)))
    (with-selected-window field
      (if (fboundp 'abort-minibuffers) (abort-minibuffers) (abort-recursive-edit)))))

(defvar-keymap lispm-desktop-app-yeetube-sheet-map
  :doc "Keys of the field of a question of Yeetube's, beside the
minibuffer's: Escape cancels, as in YouTube's dialogs."
  "<escape>" #'lispm-desktop-app-yeetube-sheet-cancel)

(defun lispm-desktop-app-yeetube--dialog-button (label command primary)
  "Return a button of the dialog reading LABEL, running COMMAND when
clicked: YouTube's blue one when PRIMARY, else its grey one."
  (let* ((colors (lispm-desktop-app-yeetube-page-colors))
         (width (+ 32 (funcall (lispm-desktop-app-yeetube-page-measure 14 'medium) label)))
         (svg (svg-create width 36))
         (map (make-sparse-keymap)))
    (svg-rectangle svg 0 0 width 36 :rx 18 :fill (plist-get colors (if primary :primary :hover)))
    (lispm-desktop-app-yeetube-page--text svg label (/ width 2.0) 23 14
                                          (plist-get colors (if primary :primary-text :text))
                                          :text-anchor "middle" :font-weight "500")
    (keymap-set map "<down-mouse-1>" #'ignore)
    (keymap-set map "<mouse-1>" command)
    (propertize " " 'display (svg-image svg :ascent 'center) 'keymap map 'mouse-face nil 'help-echo label)))

(defun lispm-desktop-app-yeetube-sheet-line (question button &optional room)
  "Return the line of Yeetube's dialog over its field: QUESTION, then Cancel
and BUTTON, the one Return presses, at its right.  QUESTION and BUTTON are
in English, as `lispm-desktop-app-yeetube-questions' has them, and shown
translated.  The buttons' width is that of their drawings and a column
more: a window without fringes keeps its last column for the sign of a
line cut.  When the question and the buttons are wider than ROOM, the
dialog's width in pixels, the buttons go on a line of their own under
the question, as a question in another language may be longer."
  (let* ((measure (lispm-desktop-app-yeetube-page-measure 14 'medium))
         (question (lispm-desktop-tr question))
         (cancel (lispm-desktop-tr "Cancel"))
         (button (lispm-desktop-tr button))
         (width (+ 32 (funcall measure cancel) 8 32 (funcall measure button) (frame-char-width))))
    (concat (propertize " " 'display '(space :width (16)))
            (propertize question
                        'face (list :family (lispm-desktop-app-yeetube-page--family) :height 160
                                    :foreground (plist-get (lispm-desktop-app-yeetube-page-colors) :text)))
            (when (and room (> (+ 16 (funcall (lispm-desktop-app-yeetube-page-measure 16) question) 16 width)
                               room))
              "\n")
            (propertize " " 'display `(space :align-to (- right (,width))))
            (lispm-desktop-app-yeetube--dialog-button cancel #'lispm-desktop-app-yeetube-sheet-cancel nil)
            (propertize " " 'display '(space :width (8)))
            (lispm-desktop-app-yeetube--dialog-button button #'lispm-desktop-app-yeetube-sheet-answer t))))

(defun lispm-desktop-app-yeetube--sheet-buffer ()
  "Return the buffer of the line over the field of Yeetube's dialog."
  (or (get-buffer lispm-desktop-app-yeetube--sheet-buffer-name)
      (with-current-buffer (get-buffer-create lispm-desktop-app-yeetube--sheet-buffer-name)
        (setq-local mode-line-format nil header-line-format nil tab-line-format nil
                    cursor-type nil cursor-in-non-selected-windows nil truncate-lines t
                    buffer-read-only t line-spacing 8
                    ;; Its lines are all it needs.
                    window-min-height 1)
        (current-buffer))))

(defun lispm-desktop-app-yeetube--paint (frame)
  "Give FRAME, the dialog's or the search box's, YouTube's colours and font."
  (let ((colors (lispm-desktop-app-yeetube-page-colors)))
    (set-face-attribute 'default frame :family (lispm-desktop-app-yeetube-page--family) :height 160
                        :background (plist-get colors :background) :foreground (plist-get colors :text))
    (set-face-attribute 'internal-border frame :background (plist-get colors :background))
    (set-face-attribute 'child-frame-border frame :background (plist-get colors :border))
    (set-face-attribute 'fringe frame :background (plist-get colors :background))))

(defun lispm-desktop-app-yeetube--make-frame (parent minibuffer name border)
  "Return a frame over PARENT, Yeetube's window, invisible until asked:
of its own minibuffer, its only window when MINIBUFFER is `only'; named
NAME, its border BORDER pixels wide."
  (let ((after-make-frame-functions nil)
        (before-make-frame-hook nil))
    (make-frame
     `((minibuffer . ,minibuffer) (parent-frame . ,parent) (name . ,name)
       (undecorated . t) (visibility . nil) (unsplittable . t)
       ;; Keys typed in Yeetube's window come to the field; shown, the
       ;; frame takes no focus from that window.
       (no-accept-focus . t) (no-focus-on-map . t)
       (no-other-frame . t) (skip-taskbar . t) (desktop-dont-save . t)
       (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
       (child-frame-border-width . ,border)
       (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
       (left-fringe . 0) (right-fringe . 0)
       (width . 60) (height . ,(if (eq minibuffer 'only) 1 3))))))

(defun lispm-desktop-app-yeetube--sheet (frame)
  "Return Yeetube's dialog over FRAME, its window, made when missing."
  (let ((sheet lispm-desktop-app-yeetube--sheet))
    (unless (and (frame-live-p sheet) (eq (frame-parent sheet) frame))
      (when (frame-live-p sheet)
        (delete-frame sheet t))
      (setq sheet (lispm-desktop-app-yeetube--make-frame frame t "Yeetube Dialog" 1)
            lispm-desktop-app-yeetube--sheet sheet)
      (let ((window (frame-root-window sheet)))
        (set-window-buffer window (lispm-desktop-app-yeetube--sheet-buffer))
        (set-window-dedicated-p window t)
        (set-window-fringes window 0 0)))
    (lispm-desktop-app-yeetube--paint sheet)
    sheet))

(defun lispm-desktop-app-yeetube--search-field (frame)
  "Return the field of the masthead's search box over FRAME, Yeetube's
window, made when missing."
  (let ((field lispm-desktop-app-yeetube--search-field))
    (unless (and (frame-live-p field) (eq (frame-parent field) frame))
      (when (frame-live-p field)
        (delete-frame field t))
      (setq field (lispm-desktop-app-yeetube--make-frame frame 'only "Yeetube Search" 0)
            lispm-desktop-app-yeetube--search-field field))
    (lispm-desktop-app-yeetube--paint field)
    field))

(defun lispm-desktop-app-yeetube--fit-sheet (&rest _)
  "Make Yeetube's dialog as tall as its line and its field: Emacs grows the
field to what it shows, the candidates of a completion under it
included, taking the room from the line, which this gives back.
This is a `post-command-hook' and `window-size-change-functions'
function of the field while it asks."
  (pcase-let ((`(,_ ,_ ,frame ,_ ,style) lispm-desktop-app-yeetube--asking))
    (when (and (frame-live-p frame) (not (eq style 'search)))
      (let ((height (+ (cdr (window-text-pixel-size (frame-root-window frame) nil nil 4000 4000))
                       (window-pixel-height (minibuffer-window frame)))))
        (unless (= (frame-text-height frame) height)
          (set-frame-height frame height nil t))))))

(defun lispm-desktop-app-yeetube--sheet-width (window)
  "Return the width in pixels of Yeetube's dialog over WINDOW, Yeetube's:
`lispm-desktop-app-yeetube-sheet-width' where its frame has room."
  (min lispm-desktop-app-yeetube-sheet-width (- (frame-inner-width (window-frame window)) 34)))

(defun lispm-desktop-app-yeetube--place (frame window style)
  "Put FRAME over WINDOW, Yeetube's: the search box's field, STYLE
`search', in the box; else the dialog, centred under the masthead, as
wide as `lispm-desktop-app-yeetube-sheet-width' where it has room."
  (let ((top (+ (window-pixel-top window) (window-tab-line-height window))))
    (if (eq style 'search)
        (pcase-let ((`(,x ,y ,w ,h) (alist-get 'input (lispm-desktop-app-yeetube-page-masthead-layout
                                                       (window-pixel-width window)
                                                       (with-current-buffer (window-buffer window)
                                                         (lispm-desktop-app-yeetube--watching-p)))))
                    (line (frame-char-height frame)))
          (set-frame-size frame (- w 32) line t)
          (set-frame-position frame (+ (window-pixel-left window) x 16) (+ top y (/ (- h line) 2))))
      (let* ((outer (frame-inner-width (window-frame window)))
             (width (lispm-desktop-app-yeetube--sheet-width window)))
        (set-frame-width frame width nil t)
        (set-frame-position frame (max 0 (/ (- outer width 2) 2))
                            (+ top (window-header-line-height window) 8))))))

(defun lispm-desktop-app-yeetube--sheet-setup ()
  "Show the field asked in, its question over it in the dialog, when it is
read from.  This is a `minibuffer-setup-hook' function."
  (pcase-let ((`(,question ,button ,frame ,window ,style) lispm-desktop-app-yeetube--asking))
    (when (and (frame-live-p frame) (eq (selected-window) (minibuffer-window frame)))
      (unless (eq style 'search)
        (with-current-buffer (lispm-desktop-app-yeetube--sheet-buffer)
          (let ((inhibit-read-only t))
            (setq-local face-remapping-alist
                        `((default :background ,(plist-get (lispm-desktop-app-yeetube-page-colors) :background))))
            (erase-buffer)
            ;; Room over the line and under it.
            (insert (propertize " " 'display '(space :height (8))) "\n"
                    (lispm-desktop-app-yeetube-sheet-line
                     question button (lispm-desktop-app-yeetube--sheet-width window))))))
      (use-local-map (make-composed-keymap lispm-desktop-app-yeetube-sheet-map (current-local-map)))
      ;; The question says what Yeetube's prompt says, the search box
      ;; that it is one.
      (let ((prompt (make-overlay (point-min) (minibuffer-prompt-end))))
        (overlay-put prompt 'invisible t)
        (overlay-put prompt 'evaporate t))
      (unless (eq style 'search)
        (setq-local line-prefix (propertize " " 'display '(space :width (16))))
        (add-hook 'post-command-hook #'lispm-desktop-app-yeetube--fit-sheet 90 t)
        (add-hook 'window-size-change-functions #'lispm-desktop-app-yeetube--fit-sheet nil t))
      (lispm-desktop-app-yeetube--place frame window style)
      (lispm-desktop-app-yeetube--fit-sheet)
      (make-frame-visible frame)
      (force-mode-line-update t)
      ;; Once a completion has drawn its candidates.
      (run-at-time 0 nil #'lispm-desktop-app-yeetube--fit-sheet))))

(defun lispm-desktop-app-yeetube--keep-field ()
  "Give the field asked in the keyboard back after a command left it in
Yeetube's window, as a click there does: the question holds the window's
keys while it asks, rather than letting them run Yeetube's commands.
This is a `post-command-hook' function while a question is open."
  (pcase-let ((`(,_ ,_ ,frame ,window ,_) lispm-desktop-app-yeetube--asking))
    (when-let* (((frame-live-p frame))
                (field (active-minibuffer-window))
                ((eq field (minibuffer-window frame)))
                ((memq (selected-window) (list window (frame-root-window frame)))))
      (select-window field))))

(defun lispm-desktop-app-yeetube-ask (question button function &optional style)
  "Return what FUNCTION returns, the question it reads from the minibuffer
asked over Yeetube's window when it asks from there: in the search box
when STYLE is `search', else in its dialog, QUESTION over the field and
BUTTON answering.  Elsewhere it asks as it would.  Asked while another
question is open, that one gets the keyboard."
  (let* ((window (selected-window))
         (frame (window-frame window)))
    (cond ((not (and (eq (lispm-desktop-app-ui-app window) 'yeetube)
                     (display-graphic-p frame)
                     ;; A frame of its own minibuffer keeps it.
                     (not (eq (window-frame (minibuffer-window frame)) frame))))
           (funcall function))
          ((active-minibuffer-window)
           (select-window (active-minibuffer-window))
           (user-error (lispm-desktop-tr "Answer the question asked first")))
          (t
           (let ((asking (if (eq style 'search)
                             (lispm-desktop-app-yeetube--search-field frame)
                           (lispm-desktop-app-yeetube--sheet frame)))
                 (minibuffer (minibuffer-window frame)))
             (setq lispm-desktop-app-yeetube--asking (list question button asking window style))
             (unwind-protect
                 (progn
                   (set-frame-parameter frame 'minibuffer (minibuffer-window asking))
                   (add-hook 'post-command-hook #'lispm-desktop-app-yeetube--keep-field)
                   (funcall function))
               (remove-hook 'post-command-hook #'lispm-desktop-app-yeetube--keep-field)
               (setq lispm-desktop-app-yeetube--asking nil)
               (when (frame-live-p frame)
                 (set-frame-parameter frame 'minibuffer minibuffer))
               (when (frame-live-p asking)
                 (make-frame-invisible asking t))
               (force-mode-line-update t)))))))

(with-eval-after-load 'yeetube
  (pcase-dolist (`(,function ,question ,button ,style) lispm-desktop-app-yeetube-questions)
    (advice-add function :around
                (lambda (ask &rest arguments)
                  (lispm-desktop-app-yeetube-ask question button (lambda () (apply ask arguments)) style))
                '((name . lispm-desktop-app-yeetube-ask))))
  (add-hook 'minibuffer-setup-hook #'lispm-desktop-app-yeetube--sheet-setup))

(provide 'lispm-desktop-app-yeetube-sheet)
;;; lispm-desktop-app-yeetube-sheet.el ends here
