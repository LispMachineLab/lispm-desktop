;;; lispm-desktop-app-yeetube.el --- Yeetube on the desktop  -*- lexical-binding: t; -*-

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

;; Yeetube, the App Store's YouTube application, as it opens on the
;; desktop: its window works as youtube.com does, the pages drawn by
;; lispm-desktop-app-yeetube-page.el, rather than as Yeetube's table.
;;
;;   window   titled Yeetube, opening on its home page rather than
;;            asking at once what to search, wide enough for its pages
;;   search   in the masthead's search box: a click on it, s or /, and
;;            the field opens in it; Return searches, Escape gives up
;;   results  a click on a video, or Return, plays it in the window, on
;;            its watch page; the chips sort the results, the button
;;            under them shows more
;;   watch    the video in YouTube's own player; Download, Save and
;;            Share under it, the channel's name showing its videos;
;;            Up next below; q, Delete or the back arrow go back
;;   asking   Yeetube's other questions, a name to save a video as, a
;;            saved video to play, its settings, in a dialog dropping
;;            from under the masthead, as YouTube's own dialogs
;;   menus    a Video menu of everything Yeetube does, with its keys
;;
;; Yeetube fetches its results in the background, then shows them in
;; the selected window: they are shown in its own window instead, where
;; the search was made.  Every way Yeetube plays a video, Return, a
;; saved video, one played before, plays it on the watch page.

;;; Code:

(require 'face-remap)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'url-parse)
(require 'url-util)
(require 'lispm-local-http)
(require 'lispm-desktop-app-ui)
(require 'lispm-desktop-app-yeetube-page)
(require 'lispm-desktop-i18n)

;; Yeetube's own variables and functions, read once it runs.
(defvar yeetube--buffer-name)
(defvar yeetube--current-url)
(defvar yeetube--continuation)
(defvar yeetube-items)
(defvar yeetube-filter)
(defvar yeetube-filter-code-alist)
(defvar yeetube-history)
(defvar yeetube-play-function)
(defvar yeetube-settings-map)
(defvar yeetube-display-thumbnails-p)
(defvar yeetube-thumbnail-size)
(defvar global-hl-line-overlay)
(declare-function yeetube-mode "yeetube" ())
(declare-function yeetube-search "yeetube" (query))
(declare-function yeetube--find-item "yeetube" (id))
(declare-function yeetube-mpv-play "yeetube-mpv" (input &optional info))
(declare-function yeetube-next-page "yeetube" ())
(declare-function yeetube-channel-videos "yeetube" (&optional channel-id))
(declare-function yeetube-download-video "yeetube" (&optional url))
(declare-function yeetube-save-video "yeetube" (arg))
(declare-function yeetube-copy-url "yeetube" ())
(declare-function keymap-popup "keymap-popup" (keymap))

;; Defined below.
(defvar lispm-desktop-app-yeetube-window-mode)
(defvar lispm-desktop-app-yeetube-row-map)
(defvar lispm-desktop-app-yeetube--asking)

;;;; The state of its window

(defvar-local lispm-desktop-app-yeetube--view nil
  "The page Yeetube's window shows: `home', `loading', `results' or `watch'.")

(defvar-local lispm-desktop-app-yeetube--watching nil
  "The video, or playlist, the watch page plays: an item of Yeetube's.")

(defvar-local lispm-desktop-app-yeetube--player nil
  "The watch page's player: its xwidget, (mpv . ID) while mpv plays ID in
its stead, or nil.")

(defvar-local lispm-desktop-app-yeetube--selected nil
  "The marker of the row drawn shaded, point on it.")

(defvar-local lispm-desktop-app-yeetube--width nil
  "The width in pixels the page was drawn for.")

(defvar-local lispm-desktop-app-yeetube--loading-more nil
  "Non-nil while more results are fetched.")

(defvar-local lispm-desktop-app-yeetube--background nil
  "The cookie of the remapping giving the window YouTube's colours.")

;;;; Opening it

(defconst lispm-desktop-app-yeetube-width 860
  "Least width in pixels of Yeetube's window as it opens, room for a page of
results beside their thumbnails.")

(defun lispm-desktop-app-yeetube ()
  "Open Yeetube's window on its home page, rather than asking at once what
to search; wide enough for its pages, where the desktop has room."
  (interactive)
  (require 'yeetube)
  (switch-to-buffer (get-buffer-create yeetube--buffer-name))
  (unless (derived-mode-p 'yeetube-mode)
    (yeetube-mode))
  (when (lispm-desktop-app-ui-app)
    (let* ((frame (selected-frame))
           (desktop (frame-parent frame))
           (width (if desktop
                      (min lispm-desktop-app-yeetube-width (- (frame-inner-width desktop) 80))
                    lispm-desktop-app-yeetube-width)))
      (when (< (frame-text-width frame) width)
        (set-frame-size frame width (frame-text-height frame) t)))))

(defun lispm-desktop-app-yeetube--setup ()
  "Make Yeetube's buffer its window's pages: their keys, see
`lispm-desktop-app-yeetube-window-mode', the masthead over them, videos
played on the watch page, and the page it is on drawn."
  (lispm-desktop-app-yeetube-window-mode 1)
  ;; Yeetube's table, drawn under the page, needs no thumbnails nor the
  ;; header line, which the masthead takes.
  (setq-local tabulated-list-use-header-line nil
              yeetube-display-thumbnails-p nil
              yeetube-play-function #'lispm-desktop-app-yeetube-watch-url
              header-line-format '(:eval (lispm-desktop-app-yeetube--masthead))
              revert-buffer-function (lambda (&rest _) (lispm-desktop-app-yeetube-render))
              line-spacing 0
              truncate-lines t)
  ;; The page shades the row point is on itself.
  (setq-local global-hl-line-mode nil)
  (when (overlayp (bound-and-true-p global-hl-line-overlay))
    (delete-overlay global-hl-line-overlay))
  (when (bound-and-true-p hl-line-mode)
    (hl-line-mode -1))
  (add-hook 'post-command-hook #'lispm-desktop-app-yeetube--follow nil t)
  (add-hook 'window-size-change-functions #'lispm-desktop-app-yeetube--resized nil t)
  (unless lispm-desktop-app-yeetube--view
    (setq lispm-desktop-app-yeetube--view (if (bound-and-true-p yeetube-items) 'results 'home)))
  (lispm-desktop-app-yeetube-render))

;;;; What it shows

(defun lispm-desktop-app-yeetube--video ()
  "Return the id of the video or playlist point is on, or nil."
  (and (derived-mode-p 'yeetube-mode) (tabulated-list-get-id)))

(defun lispm-desktop-app-yeetube--searched-p ()
  "Return non-nil once the list was asked for videos: searched, or a
channel's listed."
  (bound-and-true-p yeetube--current-url))

(defun lispm-desktop-app-yeetube--more-p ()
  "Return non-nil when YouTube has more results than those listed."
  (and (bound-and-true-p yeetube--continuation) (eq lispm-desktop-app-yeetube--view 'results)))

(defvar lispm-desktop-app-yeetube--saved nil
  "Whether videos were saved, as last read: (FILE TIME . SAVED).")

(defun lispm-desktop-app-yeetube--saved-p ()
  "Return non-nil when videos were saved to watch later, in the file where
Yeetube keeps them; read again only once the file changed, as menus ask
each time they drop."
  (let* ((file (locate-user-emacs-file "yeetube"))
         (time (file-attribute-modification-time (file-attributes file))))
    (unless (and (equal (car lispm-desktop-app-yeetube--saved) file)
                 (equal (cadr lispm-desktop-app-yeetube--saved) time))
      (setq lispm-desktop-app-yeetube--saved
            (cons file (cons time (and time
                                       (ignore-errors
                                         (with-temp-buffer
                                           (insert-file-contents file)
                                           (read (current-buffer))))
                                       t)))))
    (cddr lispm-desktop-app-yeetube--saved)))

(defun lispm-desktop-app-yeetube--fields (address)
  "Return the path of ADDRESS and the fields of its query, (PATH . FIELDS),
the fields' %XX unhexed into bytes read as UTF-8."
  (pcase-let ((`(,path . ,query) (url-path-and-query (url-generic-parse-url address))))
    (cons path
          (mapcar (lambda (field) (list (car field) (decode-coding-string (cadr field) 'utf-8)))
                  (and query (url-parse-query-string
                              (encode-coding-string (string-replace "+" "%20" query) 'utf-8)))))))

(defun lispm-desktop-app-yeetube-words (address)
  "Return the words searched for by ADDRESS, Yeetube's, or nil for an
address of no search."
  (when address
    (pcase-let ((`(,_ . ,fields) (lispm-desktop-app-yeetube--fields address)))
      (cadr (or (assoc "q" fields) (assoc "query" fields))))))

(defun lispm-desktop-app-yeetube-filter (address)
  "Return the value of `yeetube-filter' ADDRESS, Yeetube's, sorts by, or
nil."
  (when address
    (pcase-let ((`(,_ . ,fields) (lispm-desktop-app-yeetube--fields address)))
      (when-let* ((code (cadr (assoc "sp" fields))))
        (car (rassoc (url-hexify-string code) (bound-and-true-p yeetube-filter-code-alist)))))))

;;;; Showing the results where they were asked for

(defun lispm-desktop-app-yeetube--render-in-place (render &rest arguments)
  "Show Yeetube's results, RENDER called with ARGUMENTS, in the window
already showing its list, rather than in the window selected once they
come; on the results page in Yeetube's window.
This is the advice of `yeetube--render-items'."
  (let* ((buffer (get-buffer yeetube--buffer-name))
         (window (and buffer (if (eq (window-buffer) buffer)
                                 (selected-window)
                               (get-buffer-window buffer t)))))
    (if (window-live-p window)
        (with-selected-window window (apply render arguments))
      (apply render arguments))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (if lispm-desktop-app-yeetube-window-mode
            (progn
              (lispm-desktop-app-yeetube--stop)
              (setq lispm-desktop-app-yeetube--view 'results)
              (lispm-desktop-app-yeetube-render))
          (unless (tabulated-list-get-id)
            (when-let* ((first (next-single-property-change (point-min) 'tabulated-list-id)))
              (goto-char first)
              (when (window-live-p window)
                (set-window-point window first)))))))))

(defun lispm-desktop-app-yeetube--loading (&rest _)
  "Show the results page as YouTube does while it searches.
This is the advice of `yeetube--display-loading'."
  (with-current-buffer yeetube--buffer-name
    (when lispm-desktop-app-yeetube-window-mode
      (lispm-desktop-app-yeetube--stop)
      (setq lispm-desktop-app-yeetube--view 'loading)
      (lispm-desktop-app-yeetube-render))))

(defun lispm-desktop-app-yeetube--appended (&rest _)
  "Draw the results page again once more results came, point where it was.
This is the advice of `yeetube-ui-append'."
  (when (and lispm-desktop-app-yeetube-window-mode (eq lispm-desktop-app-yeetube--view 'results))
    (setq lispm-desktop-app-yeetube--loading-more nil)
    (lispm-desktop-app-yeetube-render t)))

(defconst lispm-desktop-app-yeetube--stand-in-width (length "[[01234567890.jpg]]")
  "Width in columns of the stand-in Yeetube writes for a thumbnail until it
comes, as [[ID.jpg]], an id of YouTube's 11 characters.")

(defun lispm-desktop-app-yeetube--whole-stand-ins (format)
  "Return FORMAT, of Yeetube's table, its column of thumbnails as wide as
their stand-ins: one cut to the column is never found again once its
thumbnail comes, and its cut name stays in the table, as Yeetube shows it
outside its window.  This is the advice of
`yeetube-ui--tabulated-list-format'."
  (when (and (> (length format) 0) (equal (car (aref format 0)) "Thumbnail"))
    (setf (nth 1 (aref format 0)) (max (nth 1 (aref format 0)) lispm-desktop-app-yeetube--stand-in-width)))
  format)

(defun lispm-desktop-app-yeetube--blank-stand-in (row)
  "Return ROW, of Yeetube's table, its thumbnail's stand-in shown as blank
room the thumbnail's size until the thumbnail comes, rather than as the
name of its file.  This is the advice of `yeetube-ui--entry-to-row'."
  (let ((cells (cadr row)))
    (when (and (bound-and-true-p yeetube-display-thumbnails-p) (vectorp cells) (> (length cells) 0)
               (stringp (aref cells 0)) (string-prefix-p "[[" (aref cells 0))
               (not (get-text-property 0 'display (aref cells 0))))
      (pcase-let ((`(,width . ,height) (bound-and-true-p yeetube-thumbnail-size)))
        (aset cells 0 (propertize (aref cells 0) 'display
                                  `(space :width (,(or width 120)) :height (,(or height 90))))))))
  row)

(with-eval-after-load 'yeetube
  (advice-add 'yeetube--render-items :around #'lispm-desktop-app-yeetube--render-in-place)
  (advice-add 'yeetube--display-loading :after #'lispm-desktop-app-yeetube--loading)
  (advice-add 'yeetube-ui-append :after #'lispm-desktop-app-yeetube--appended)
  (advice-add 'yeetube-ui--tabulated-list-format :filter-return #'lispm-desktop-app-yeetube--whole-stand-ins)
  (advice-add 'yeetube-ui--entry-to-row :filter-return #'lispm-desktop-app-yeetube--blank-stand-in))

(require 'lispm-desktop-app-yeetube-player "app-yeetube/lispm-desktop-app-yeetube-player")

;;;; Acting on the pages

(defun lispm-desktop-app-yeetube-sort (filter)
  "Search again for what was searched, sorted as FILTER says, a value of
`yeetube-filter'."
  (if-let* ((words (lispm-desktop-app-yeetube-words (lispm-desktop-app-yeetube--searched-p))))
      (let ((yeetube-filter filter))
        (yeetube-search words))
    (user-error (lispm-desktop-tr "Search first"))))

(defun lispm-desktop-app-yeetube-more ()
  "Show more results under those listed."
  (interactive)
  (when (bound-and-true-p yeetube--continuation)
    (setq lispm-desktop-app-yeetube--loading-more t)
    (save-excursion
      (goto-char (point-max))
      (forward-line -1)
      (when (eq (plist-get (lispm-desktop-app-yeetube--row) :kind) 'more)
        (plist-put (lispm-desktop-app-yeetube--row) :state t)
        (lispm-desktop-app-yeetube--redraw (point) nil)))
    (call-interactively #'yeetube-next-page)))

(defun lispm-desktop-app-yeetube--act (row action)
  "Do ACTION of ROW, at point: a button of it, or what the row is for."
  (pcase action
    ('search (lispm-desktop-app-yeetube-search))
    ('more (lispm-desktop-app-yeetube-more))
    ('channel (call-interactively #'yeetube-channel-videos))
    ('download (call-interactively #'yeetube-download-video))
    ('save (call-interactively #'yeetube-save-video))
    ('share (call-interactively #'yeetube-copy-url))
    ((pred stringp) (lispm-desktop-app-yeetube-sort action))
    (_ (pcase (plist-get row :kind)
         ((or 'result 'compact) (lispm-desktop-app-yeetube-watch (plist-get row :item)))
         ('more (lispm-desktop-app-yeetube-more))
         ('message (when (plist-get row :button) (lispm-desktop-app-yeetube-search)))))))

(defun lispm-desktop-app-yeetube--hit (hits x y)
  "Return the action of HITS, ((ACTION X Y WIDTH HEIGHT) ...), at X, Y."
  (car (seq-find (pcase-lambda (`(,_ ,left ,top ,width ,height))
                   (and (<= left x (+ left width)) (<= top y (+ top height))))
                 hits)))

(defun lispm-desktop-app-yeetube-click (event)
  "Do what is clicked on a page: a button of a row, or what the row is
for, as playing a video.  While a question is open, its field keeps the
keyboard instead."
  (interactive "e")
  (if-let* ((field (active-minibuffer-window)))
      (select-window field)
    (mouse-set-point event)
    (when-let* ((row (lispm-desktop-app-yeetube--row)))
      (pcase-let ((`(,x . ,y) (or (posn-object-x-y (event-start event)) '(0 . 0))))
        (lispm-desktop-app-yeetube--act row (lispm-desktop-app-yeetube--hit (plist-get row :hits) x y))))))

(defun lispm-desktop-app-yeetube-activate ()
  "Do what the row point is on is for: play its video, show more results,
or search."
  (interactive)
  (when-let* ((row (lispm-desktop-app-yeetube--row)))
    (lispm-desktop-app-yeetube--act row nil)))

(defvar-keymap lispm-desktop-app-yeetube-row-map
  :doc "Keys of a row of Yeetube's pages: a click does what it is for."
  "<down-mouse-1>" #'ignore
  "<mouse-1>" #'lispm-desktop-app-yeetube-click
  "<double-down-mouse-1>" #'ignore
  "<double-mouse-1>" #'ignore)

;;;; The masthead

(defun lispm-desktop-app-yeetube--searching-p ()
  "Return non-nil while the search box's field is open."
  (eq (nth 4 lispm-desktop-app-yeetube--asking) 'search))

(defun lispm-desktop-app-yeetube-masthead-click (event)
  "Do what is clicked in the masthead: go back, home, or search."
  (interactive "e")
  (pcase-let* ((posn (event-start event))
               (`(,x . ,y) (or (posn-object-x-y posn) '(0 . 0)))
               (window (posn-window posn)))
    (with-selected-window window
      (pcase (lispm-desktop-app-yeetube--hit
              (mapcar (pcase-lambda (`(,part . ,rect)) (cons part rect))
                      (lispm-desktop-app-yeetube-page-masthead-layout
                       (window-pixel-width window) (lispm-desktop-app-yeetube--watching-p)))
              x y)
        ('back (lispm-desktop-app-yeetube-back))
        ('logo (lispm-desktop-app-yeetube-home))
        ('input (lispm-desktop-app-yeetube-search))
        ('button (if (lispm-desktop-app-yeetube--searching-p)
                     (lispm-desktop-app-yeetube-sheet-answer)
                   (lispm-desktop-app-yeetube-search)))))))

(defvar-keymap lispm-desktop-app-yeetube-masthead-map
  :doc "Keys of the masthead of Yeetube's pages."
  "<header-line> <down-mouse-1>" #'ignore
  "<header-line> <mouse-1>" #'lispm-desktop-app-yeetube-masthead-click)

(defvar lispm-desktop-app-yeetube--masthead nil
  "The masthead last drawn: (WHAT . STRING), WHAT what it shows.")

(defun lispm-desktop-app-yeetube--masthead ()
  "Return the masthead over Yeetube's pages, as its window's header line;
drawn again only once what it shows changed, as the header line is read
at every redisplay."
  (let ((what (list (window-pixel-width)
                    (lispm-desktop-app-yeetube-words (lispm-desktop-app-yeetube--searched-p))
                    (lispm-desktop-app-yeetube--searching-p)
                    (lispm-desktop-app-yeetube--watching-p)
                    (lispm-desktop-app-yeetube-page-colors)
                    ;; Its placeholder is in words of this language.
                    (lispm-desktop-current-language))))
    (unless (equal what (car lispm-desktop-app-yeetube--masthead))
      (setq lispm-desktop-app-yeetube--masthead
            (cons what (propertize " " 'display (svg-image (apply #'lispm-desktop-app-yeetube-page-masthead
                                                                  (take 4 what))
                                                           :ascent 'center)
                                   'keymap lispm-desktop-app-yeetube-masthead-map))))
    (cdr lispm-desktop-app-yeetube--masthead)))

(require 'lispm-desktop-app-yeetube-sheet "app-yeetube/lispm-desktop-app-yeetube-sheet")

;;;; Its window's keys

(defun lispm-desktop-app-yeetube-search ()
  "Search YouTube, asking what for in the masthead's search box; while a
question is open, give its field the keyboard instead, as clicking the
box again would."
  (interactive)
  (if-let* ((field (active-minibuffer-window)))
      (select-window field)
    (call-interactively #'yeetube-search)))

(defvar-keymap lispm-desktop-app-yeetube-window-mode-map
  :doc "Keys of Yeetube's pages in its window, beside Yeetube's own: s and
/ search, as on youtube.com; Return does what the row point is on is for,
as playing its video; q and Delete leave the watch page."
  "<remap> <yeetube-search>" #'lispm-desktop-app-yeetube-search
  "/" #'lispm-desktop-app-yeetube-search
  "RET" #'lispm-desktop-app-yeetube-activate
  "q" `(menu-item "" lispm-desktop-app-yeetube-back :filter ,(lambda (command)
                                                              (and (lispm-desktop-app-yeetube--watching-p) command)))
  "DEL" `(menu-item "" lispm-desktop-app-yeetube-back :filter ,(lambda (command)
                                                                (and (lispm-desktop-app-yeetube--watching-p) command))))

(define-minor-mode lispm-desktop-app-yeetube-window-mode
  "Yeetube's buffer as its window's pages.
\\{lispm-desktop-app-yeetube-window-mode-map}"
  :lighter nil)

;;;; Its window

(defun lispm-desktop-app-yeetube-settings ()
  "Show Yeetube's settings: quality, results, where downloads go."
  (interactive)
  (keymap-popup yeetube-settings-map))

(defun lispm-desktop-app-yeetube-play-in-mpv ()
  "Play the video point is on in mpv's window, as Yeetube plays it."
  (interactive)
  (when-let* ((item (yeetube--find-item (lispm-desktop-app-yeetube--video))))
    (yeetube-mpv-play (lispm-desktop-app-yeetube--url item) (plist-get item :title))))

(defun lispm-desktop-app-yeetube--menu-items ()
  "Return the items of Yeetube's Video menu."
  (let ((video (lispm-desktop-app-yeetube--video))
        (saved (lispm-desktop-app-yeetube--saved-p))
        (searched (lispm-desktop-app-yeetube-words (lispm-desktop-app-yeetube--searched-p)))
        (sorted (or (lispm-desktop-app-yeetube-filter (lispm-desktop-app-yeetube--searched-p))
                    (bound-and-true-p yeetube-filter))))
    `((:label ,(lispm-desktop-tr "Play") :action lispm-desktop-app-yeetube-activate :key "RET" :enabled ,(and video t))
      (:label ,(lispm-desktop-tr "Play in mpv") :action lispm-desktop-app-yeetube-play-in-mpv :enabled ,(and video t))
      (:label ,(lispm-desktop-tr "Back to Results") :action lispm-desktop-app-yeetube-back :key "q"
       :enabled ,(lispm-desktop-app-yeetube--watching-p))
      (:label ,(lispm-desktop-tr "Play Again…") :action yeetube-replay
       :enabled ,(and (bound-and-true-p yeetube-history) t))
      (:label ,(lispm-desktop-tr "Play Saved…") :action yeetube-play-saved-video :enabled ,(and saved t))
      separator
      (:label ,(lispm-desktop-tr "Search…") :action lispm-desktop-app-yeetube-search :key "/")
      (:label ,(lispm-desktop-tr "More Results") :action lispm-desktop-app-yeetube-more :key "M-n"
       :enabled ,(and (lispm-desktop-app-yeetube--more-p) t))
      ,@(mapcar (pcase-lambda (`(,_ ,filter ,item))
                  (list :label (lispm-desktop-tr item) :action (lambda () (lispm-desktop-app-yeetube-sort filter))
                        :enabled (and searched t) :checked (equal filter sorted)))
                lispm-desktop-app-yeetube-page-sorts)
      separator
      (:label ,(lispm-desktop-tr "Download") :action yeetube-download-video :enabled ,(and video t))
      (:label ,(lispm-desktop-tr "Save to Watch Later…") :action yeetube-save-video :enabled ,(and video t))
      (:label ,(lispm-desktop-tr "Share: Copy URL") :action yeetube-copy-url :enabled ,(and video t))
      (:label ,(lispm-desktop-tr "Open in Browser") :action yeetube-browse-url :enabled ,(and video t))
      (:label ,(lispm-desktop-tr "Channel’s Videos") :action yeetube-channel-videos :enabled ,(and video t))
      (:label ,(lispm-desktop-tr "Remove Saved…") :action yeetube-remove-saved-video :enabled ,(and saved t))
      separator
      (:label ,(lispm-desktop-tr "Settings…") :action lispm-desktop-app-yeetube-settings :key "o"))))

(lispm-desktop-app-ui-define 'yeetube-mode
  :app 'yeetube
  :run #'lispm-desktop-app-yeetube
  :title "Yeetube"
  :buttons nil
  :status #'ignore
  :cursor nil
  :setup #'lispm-desktop-app-yeetube--setup
  :menu `(,(lispm-desktop-tr-noop "Video") . lispm-desktop-app-yeetube--menu-items)
  :keys `(("s  /" . ,(lispm-desktop-tr-noop "Search YouTube"))
          ("C-n  C-p" . ,(lispm-desktop-tr-noop "Next and previous video"))
          ("Return" . ,(lispm-desktop-tr-noop "Play the video here, as a click does"))
          ("q  Delete" . ,(lispm-desktop-tr-noop "Back to the results"))
          ("d" . ,(lispm-desktop-tr-noop "Download it"))
          ("S" . ,(lispm-desktop-tr-noop "Save it to watch later"))
          ("C" . ,(lispm-desktop-tr-noop "Copy its URL, to share it"))
          ("P" . ,(lispm-desktop-tr-noop "Play a saved video"))
          ("r" . ,(lispm-desktop-tr-noop "Play one played before"))
          ("M-n" . ,(lispm-desktop-tr-noop "More results"))
          ("c" . ,(lispm-desktop-tr-noop "The channel’s videos"))
          ("b" . ,(lispm-desktop-tr-noop "Open it in the browser"))
          ("o" . ,(lispm-desktop-tr-noop "Settings"))
          ("h" . ,(lispm-desktop-tr-noop "All of Yeetube’s commands"))
          ("Esc" . ,(lispm-desktop-tr-noop "Take back a question asked"))))

(provide 'lispm-desktop-app-yeetube)
;;; lispm-desktop-app-yeetube.el ends here
