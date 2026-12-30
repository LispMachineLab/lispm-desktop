;;; lispm-desktop-app-yeetube-player.el --- Yeetube pages and playback  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Draw the current page and manage the lifetime of its embedded player.

;;; Code:

(require 'face-remap)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'url-util)
(require 'lispm-local-http)
(require 'lispm-desktop-app-yeetube-page)
(require 'lispm-desktop-i18n)

(declare-function yeetube--find-item "yeetube" (id))
(declare-function yeetube-mpv-play "yeetube-mpv" (input &optional info))
(declare-function kill-xwidget "xwidget" (xwidget))
(declare-function make-xwidget "xwidget.c" (type title width height arguments &optional buffer related))
(declare-function xwidget-live-p "xwidget.c" (object))
(declare-function xwidget-resize "xwidget.c" (xwidget new-width new-height))
(declare-function xwidget-webkit-goto-uri "xwidget.c" (xwidget uri))
(declare-function xwidget-put "xwidget.c" (xwidget propname value))
(declare-function set-xwidget-query-on-exit-flag "xwidget.c" (xwidget flag))
(declare-function xwidget-get "xwidget.c" (xwidget propname))
(declare-function lispm-desktop-app-yeetube--video "lispm-desktop-app-yeetube" ())
(declare-function lispm-desktop-app-yeetube--searched-p "lispm-desktop-app-yeetube" ())
(declare-function lispm-desktop-app-yeetube--fields "lispm-desktop-app-yeetube" (address))
(declare-function lispm-desktop-app-yeetube-filter "lispm-desktop-app-yeetube" (address))

(defvar yeetube--buffer-name)
(defvar yeetube--continuation)
(defvar yeetube-items)
(defvar yeetube-filter)
(defvar yeetube-play-function)
(defvar lispm-desktop-app-yeetube-window-mode)
(defvar lispm-desktop-app-yeetube-row-map)
(defvar lispm-desktop-app-yeetube--view)
(defvar lispm-desktop-app-yeetube--watching)
(defvar lispm-desktop-app-yeetube--player)
(defvar lispm-desktop-app-yeetube--selected)
(defvar lispm-desktop-app-yeetube--width)
(defvar lispm-desktop-app-yeetube--loading-more)
(defvar lispm-desktop-app-yeetube--background)

;;;; The pages in the buffer
;;
;; Each row of a page is a line whose text is its title, displayed as
;; the row's drawing; the line carries the row, (:kind KIND :item ITEM
;; ...), and a video's `tabulated-list-id'.

(defvar lispm-desktop-app-yeetube--images (make-hash-table :test #'equal)
  "The rows drawn: (KIND ID WIDTH SELECTED THUMBNAIL DARK STATE LANGUAGE)
to their image, LANGUAGE the one their words are in.")

(defun lispm-desktop-app-yeetube--window ()
  "Return the window showing Yeetube's buffer, the selected one first."
  (if (eq (window-buffer) (current-buffer))
      (selected-window)
    (get-buffer-window (current-buffer) t)))

(defun lispm-desktop-app-yeetube--page-width ()
  "Return the width in pixels pages are drawn for, the window's."
  (if-let* ((window (lispm-desktop-app-yeetube--window)))
      (window-body-width window t)
    (or lispm-desktop-app-yeetube--width 820)))

(defun lispm-desktop-app-yeetube--draw (row width selected)
  "Return (IMAGE . HITS) of ROW drawn WIDTH pixels wide, shaded when
SELECTED, HITS where its buttons are, see the page's drawings."
  (let* ((item (plist-get row :item))
         (kind (plist-get row :kind))
         (key (list kind (plist-get item :id) width selected
                    (stringp (gethash (plist-get item :id) lispm-desktop-app-yeetube-page--thumbnails))
                    (eq (lispm-desktop-app-yeetube-page-colors) lispm-desktop-app-yeetube-page-dark)
                    (plist-get row :state)
                    (lispm-desktop-current-language))))
    (or (and (memq kind '(result compact)) (gethash key lispm-desktop-app-yeetube--images))
        (let* ((drawn (pcase kind
                        ('result (list (lispm-desktop-app-yeetube-page-result item width selected)))
                        ('compact (list (lispm-desktop-app-yeetube-page-compact item width selected)))
                        ('skeleton (list (lispm-desktop-app-yeetube-page-skeleton width)))
                        ('heading (list (lispm-desktop-app-yeetube-page-heading width (plist-get row :text))))
                        ('chips (lispm-desktop-app-yeetube-page-chips width (plist-get row :state)))
                        ('more (lispm-desktop-app-yeetube-page-more width (plist-get row :state)))
                        ('info (lispm-desktop-app-yeetube-page-info item width))
                        ('message (lispm-desktop-app-yeetube-page-message
                                   width (plist-get row :title) (plist-get row :text) (plist-get row :button)))))
               (image (cons (svg-image (car drawn) :ascent 'center) (cdr drawn))))
          (when (memq kind '(result compact))
            (puthash key image lispm-desktop-app-yeetube--images))
          image))))

(defun lispm-desktop-app-yeetube--insert-row (row text width)
  "Insert ROW as a line of the page, its text TEXT, drawn WIDTH pixels wide."
  (let* ((row (copy-sequence row))
         (start (point))
         (drawn (lispm-desktop-app-yeetube--draw row width nil))
        (id (and (memq (plist-get row :kind) '(result compact info))
                 (plist-get (plist-get row :item) :id))))
    (insert (if (string-empty-p (or text "")) " " (replace-regexp-in-string "\n" " " text)))
    (put-text-property start (point) 'display (car drawn))
    (insert "\n")
    (add-text-properties start (point)
                         `(lispm-desktop-app-yeetube-row ,(plist-put row :hits (cdr drawn))
                           keymap ,lispm-desktop-app-yeetube-row-map
                           ,@(when id (list 'tabulated-list-id id))
                           help-echo ,(and (plist-get row :item) (plist-get (plist-get row :item) :title))))))


(defun lispm-desktop-app-yeetube--position (id)
  "Return the start of the first row of the video of ID, or nil."
  (save-excursion
    (goto-char (point-min))
    (let ((found nil))
      (while (and (not found) (not (eobp)))
        (if (equal (get-text-property (point) 'tabulated-list-id) id)
            (setq found (point))
          (forward-line 1)))
      found)))

(defun lispm-desktop-app-yeetube--row (&optional position)
  "Return the row at POSITION, by default point's, or nil."
  (get-text-property (or position (point)) 'lispm-desktop-app-yeetube-row))

(defun lispm-desktop-app-yeetube--redraw (start selected)
  "Draw the row of the line at START again, shaded when SELECTED."
  (when-let* ((row (lispm-desktop-app-yeetube--row start)))
    (save-excursion
      (goto-char start)
      (let ((drawn (lispm-desktop-app-yeetube--draw row lispm-desktop-app-yeetube--width selected)))
        (with-silent-modifications
          (put-text-property (line-beginning-position) (line-end-position) 'display (car drawn))
          (put-text-property (line-beginning-position) (min (point-max) (1+ (line-end-position)))
                             'lispm-desktop-app-yeetube-row (plist-put row :hits (cdr drawn))))))))

(defun lispm-desktop-app-yeetube--selectable-p (row)
  "Return non-nil when ROW is one point shades, a video's."
  (memq (plist-get row :kind) '(result compact)))

(defun lispm-desktop-app-yeetube--follow ()
  "Shade the row point is on, and no other, as youtube.com shades the video
under the mouse.  This is a `post-command-hook' function of the pages."
  (let* ((row (lispm-desktop-app-yeetube--row))
         (start (and (lispm-desktop-app-yeetube--selectable-p row) (line-beginning-position)))
         (old (and lispm-desktop-app-yeetube--selected (marker-position lispm-desktop-app-yeetube--selected))))
    (unless (eql start old)
      (when old
        (lispm-desktop-app-yeetube--redraw old nil))
      (if start
          (progn
            (lispm-desktop-app-yeetube--redraw start t)
            (setq lispm-desktop-app-yeetube--selected (copy-marker start)))
        (setq lispm-desktop-app-yeetube--selected nil)))))

(defun lispm-desktop-app-yeetube--insert-player (item width)
  "Insert the watch page's player of ITEM, playing it, for a page WIDTH
pixels wide: YouTube's own, through WebKit; without WebKit, ITEM plays in
mpv, its thumbnail in the player's place."
  (pcase-let* ((window (lispm-desktop-app-yeetube--window))
               (`(,w . ,h) (lispm-desktop-app-yeetube-page-player-size
                            width (if window (window-body-height window t) 600)))
               (start (point)))
    (insert (propertize " " 'display `(space :align-to (,(round (- (/ width 2.0) (/ w 2.0)))))))
    (if (not (featurep 'xwidget-internal))
        (progn
          (insert (propertize " " 'display
                              (svg-image (let ((svg (svg-create w h)))
                                           (lispm-desktop-app-yeetube-page--thumbnail-at
                                            svg item 0 0 w h 12 (lispm-desktop-app-yeetube-page-colors))
                                           svg))))
          (unless (equal lispm-desktop-app-yeetube--player (cons 'mpv (plist-get item :id)))
            (yeetube-mpv-play (lispm-desktop-app-yeetube--url item) (plist-get item :title))
            (setq lispm-desktop-app-yeetube--player (cons 'mpv (plist-get item :id)))))
      (require 'xwidget)
      (let ((url (lispm-desktop-app-yeetube--player-url item))
            (player lispm-desktop-app-yeetube--player))
        (if (and player (xwidget-live-p player))
            (progn
              (xwidget-resize player w h)
              (unless (equal (xwidget-get player 'lispm-desktop-app-yeetube-url) url)
                (xwidget-webkit-goto-uri player url)))
          (setq player (make-xwidget 'webkit "Yeetube" w h nil (current-buffer)))
          ;; Killing the buffer, or Emacs, need not ask about it.
          (set-xwidget-query-on-exit-flag player nil)
          ;; Its page loaded before the player shows in the window shows
          ;; nothing of YouTube's: it is loaded once the window shows it.
          (let ((new player))
            (run-at-time 0.3 nil (lambda ()
                                   (when (xwidget-live-p new)
                                     (xwidget-webkit-goto-uri new url))))))
        (xwidget-put player 'lispm-desktop-app-yeetube-url url)
        (setq lispm-desktop-app-yeetube--player player)
        (insert (propertize " " 'display (list 'xwidget :xwidget player)))))
    (insert "\n")
    (add-text-properties start (point) `(lispm-desktop-app-yeetube-row (:kind player :item ,item)
                                         ,@(when (yeetube--find-item (plist-get item :id))
                                             (list 'tabulated-list-id (plist-get item :id)))))))

(defun lispm-desktop-app-yeetube-render (&optional keep)
  "Draw the page Yeetube's window shows anew, see
`lispm-desktop-app-yeetube--view'; point on the video it was on when
KEEP, else on the page's first."
  (let* ((width (lispm-desktop-app-yeetube--page-width))
         (keep (and keep (lispm-desktop-app-yeetube--video)))
         (items (bound-and-true-p yeetube-items))
         (inhibit-read-only t))
    (setq lispm-desktop-app-yeetube--width width
          lispm-desktop-app-yeetube--selected nil)
    ;; Round the player, as between rows, the window in the page's colours.
    (let ((colors (lispm-desktop-app-yeetube-page-colors)))
      (when lispm-desktop-app-yeetube--background
        (face-remap-remove-relative lispm-desktop-app-yeetube--background))
      (setq lispm-desktop-app-yeetube--background
            (face-remap-add-relative 'default :background (plist-get colors :background)
                                     :foreground (plist-get colors :text))))
    (with-silent-modifications
      (erase-buffer)
      (pcase lispm-desktop-app-yeetube--view
        ('loading
         (dotimes (_ 4)
           (lispm-desktop-app-yeetube--insert-row '(:kind skeleton) "" width)))
        ('results
         (lispm-desktop-app-yeetube--insert-row
          (list :kind 'chips :state (or (lispm-desktop-app-yeetube-filter (lispm-desktop-app-yeetube--searched-p))
                                        (bound-and-true-p yeetube-filter)))
          (lispm-desktop-tr "Sort") width)
         (if items
             (dolist (item items)
               (lispm-desktop-app-yeetube--insert-row (list :kind 'result :item item) (plist-get item :title) width))
           (let ((title (lispm-desktop-tr "No results found")))
             (lispm-desktop-app-yeetube--insert-row
              `(:kind message :title ,title :text ,(lispm-desktop-tr "Try different words, or fewer of them."))
              title width)))
         (when (bound-and-true-p yeetube--continuation)
           (lispm-desktop-app-yeetube--insert-row (list :kind 'more :state lispm-desktop-app-yeetube--loading-more)
                                                  (lispm-desktop-tr "Show more results") width)))
        ('watch
         (let ((item lispm-desktop-app-yeetube--watching))
           (lispm-desktop-app-yeetube--insert-player item width)
           (lispm-desktop-app-yeetube--insert-row (list :kind 'info :item item) (plist-get item :title) width)
           (let ((others (seq-remove (lambda (other) (equal (plist-get other :id) (plist-get item :id))) items)))
             (when others
               (let ((heading (lispm-desktop-tr "Up next")))
                 (lispm-desktop-app-yeetube--insert-row `(:kind heading :text ,heading) heading width))
               (dolist (other others)
                 (lispm-desktop-app-yeetube--insert-row (list :kind 'compact :item other)
                                                        (plist-get other :title) width))))))
        (_
         (let ((title (lispm-desktop-tr "Search to get started")))
           (lispm-desktop-app-yeetube--insert-row
            `(:kind message :title ,title
                    :text ,(lispm-desktop-tr "Find videos on YouTube; they play right here, in this window.")
                    :button ,(lispm-desktop-tr "Search"))
            title width)))))
    (goto-char (point-min))
    (if-let* ((at (and keep (lispm-desktop-app-yeetube--position keep))))
        (goto-char at)
      (when-let* ((first (seq-find (lambda (position)
                                     (lispm-desktop-app-yeetube--selectable-p
                                      (lispm-desktop-app-yeetube--row position)))
                                   (let (starts)
                                     (save-excursion
                                       (goto-char (point-min))
                                       (while (not (eobp))
                                         (push (point) starts)
                                         (forward-line 1)))
                                     (nreverse starts)))))
        (unless (eq lispm-desktop-app-yeetube--view 'watch)
          (goto-char first))))
    (when-let* ((window (lispm-desktop-app-yeetube--window)))
      (set-window-point window (point))
      (unless keep
        (set-window-start window (point-min))))
    (lispm-desktop-app-yeetube--follow)
    (force-mode-line-update)))

(defun lispm-desktop-app-yeetube--resized (window)
  "Draw the page again for WINDOW's new width.
This is a `window-size-change-functions' function of the pages."
  (with-current-buffer (window-buffer window)
    (unless (eql (window-body-width window t) lispm-desktop-app-yeetube--width)
      (lispm-desktop-app-yeetube-render t))))

(defun lispm-desktop-app-yeetube--thumbnail-came (id)
  "Draw again the rows of Yeetube's window showing the video of ID, its
thumbnail come.  This is one of
`lispm-desktop-app-yeetube-page-thumbnail-functions'."
  (when-let* ((buffer (and (boundp 'yeetube--buffer-name) (get-buffer yeetube--buffer-name))))
    (with-current-buffer buffer
      (when lispm-desktop-app-yeetube-window-mode
        (save-excursion
          (goto-char (point-min))
          (while (not (eobp))
            (let ((row (lispm-desktop-app-yeetube--row)))
              (when (equal (plist-get (plist-get row :item) :id) id)
                (lispm-desktop-app-yeetube--redraw
                 (point) (and lispm-desktop-app-yeetube--selected
                              (= (point) lispm-desktop-app-yeetube--selected)))))
            (forward-line 1)))))))

(add-hook 'lispm-desktop-app-yeetube-page-thumbnail-functions #'lispm-desktop-app-yeetube--thumbnail-came)

;;;; Watching

(defvar lispm-desktop-app-yeetube--server nil
  "The server of the player's page, on this machine.")

(defun lispm-desktop-app-yeetube-serve (method path _headers _body)
  "Answer the request METHOD PATH of the player's page: /watch/ID or
/playlist/ID, the page of the player of that video or playlist; nothing
else.  This is the handler of `lispm-desktop-app-yeetube--server'."
  (if (and (equal method "GET")
           (string-match "\\`/\\(watch\\|playlist\\)/\\([A-Za-z0-9_-]+\\)\\'" path))
      (list "200 OK"
            (encode-coding-string
             (lispm-desktop-app-yeetube-page-player-html
              (list :id (match-string 2 path) :type (if (equal (match-string 1 path) "playlist") 'playlist 'video)))
             'utf-8)
            "text/html; charset=utf-8")
    (list "404 Not Found")))

(defun lispm-desktop-app-yeetube--player-url (item)
  "Return the address of the page of ITEM's player, served on this machine,
its server started the first time."
  (unless (process-live-p lispm-desktop-app-yeetube--server)
    (setq lispm-desktop-app-yeetube--server
          (lispm-local-http-serve "lispm-desktop-yeetube-player" #'always
                                  #'lispm-desktop-app-yeetube-serve)))
  (format "http://127.0.0.1:%d/%s/%s" (process-contact lispm-desktop-app-yeetube--server :service)
          (if (eq (plist-get item :type) 'playlist) "playlist" "watch")
          (url-hexify-string (plist-get item :id))))

(defun lispm-desktop-app-yeetube--url (item)
  "Return the address of ITEM on YouTube."
  (format (if (eq (plist-get item :type) 'playlist)
              "https://youtube.com/playlist?list=%s"
            "https://youtube.com/watch?v=%s")
          (plist-get item :id)))

(defun lispm-desktop-app-yeetube-watch (item)
  "Play ITEM, an item of Yeetube's, on the watch page in Yeetube's window."
  (setq lispm-desktop-app-yeetube--watching item
        lispm-desktop-app-yeetube--view 'watch)
  (lispm-desktop-app-yeetube-render))

(defun lispm-desktop-app-yeetube-watch-url (url &optional title)
  "Play the video or playlist at URL, of TITLE, on the watch page; one of
no address YouTube's player plays, in mpv.  This is Yeetube's
`yeetube-play-function' in its window, so that whichever way it plays a
video, the video plays there."
  (let* ((fields (cdr (lispm-desktop-app-yeetube--fields url)))
         (video (cadr (assoc "v" fields)))
         (list (cadr (assoc "list" fields)))
         (id (or video list)))
    (cond ((or (null id) (equal id "nil"))
           (yeetube-mpv-play url title))
          (t
           (with-current-buffer yeetube--buffer-name
             (lispm-desktop-app-yeetube-watch
              (or (yeetube--find-item id)
                  (list :id id :title (or title "") :type (if video 'video 'playlist)))))))
    nil))

(defun lispm-desktop-app-yeetube--stop ()
  "Stop the watch page's player: its xwidget is killed, or mpv quits."
  (let ((player lispm-desktop-app-yeetube--player))
    (cond ((consp player)
           (when-let* ((process (get-process "yeetube-mpv")))
             (delete-process process)))
          (player
           (ignore-errors (kill-xwidget player)))))
  (setq lispm-desktop-app-yeetube--player nil))

(defun lispm-desktop-app-yeetube--watching-p ()
  "Return non-nil while Yeetube's window plays a video."
  (eq lispm-desktop-app-yeetube--view 'watch))

(defun lispm-desktop-app-yeetube-back ()
  "Leave the watch page for the results, the video stopped, point on it."
  (interactive)
  (when (lispm-desktop-app-yeetube--watching-p)
    (let ((id (plist-get lispm-desktop-app-yeetube--watching :id)))
      (lispm-desktop-app-yeetube--stop)
      (setq lispm-desktop-app-yeetube--view (if (bound-and-true-p yeetube-items) 'results 'home))
      (lispm-desktop-app-yeetube-render)
      (when-let* ((at (lispm-desktop-app-yeetube--position id)))
        (goto-char at)
        (when-let* ((window (lispm-desktop-app-yeetube--window)))
          (set-window-point window at))
        (lispm-desktop-app-yeetube--follow)))))

(defun lispm-desktop-app-yeetube-home ()
  "Go to Yeetube's home page, as YouTube's logo does, the video stopped."
  (interactive)
  (lispm-desktop-app-yeetube--stop)
  (setq lispm-desktop-app-yeetube--view 'home)
  (lispm-desktop-app-yeetube-render))

(defun lispm-desktop-app-yeetube--hidden (&optional closing)
  "Stop the watch page's video once no window shows Yeetube's buffer but
those of CLOSING, a frame being deleted, as its window closing: it would
play on unseen.  This is one of `window-buffer-change-functions' and
`delete-frame-functions'."
  (when-let* ((buffer (and (boundp 'yeetube--buffer-name) (get-buffer yeetube--buffer-name))))
    (with-current-buffer buffer
      (when (and lispm-desktop-app-yeetube--player
                 (not (seq-find (lambda (window)
                                  (not (and (frame-live-p closing) (eq (window-frame window) closing))))
                                (get-buffer-window-list buffer nil t))))
        (lispm-desktop-app-yeetube--stop)
        (setq lispm-desktop-app-yeetube--view (if (bound-and-true-p yeetube-items) 'results 'home))
        (lispm-desktop-app-yeetube-render)))))

(add-hook 'window-buffer-change-functions (lambda (_) (lispm-desktop-app-yeetube--hidden)))
(add-hook 'delete-frame-functions #'lispm-desktop-app-yeetube--hidden)

(provide 'lispm-desktop-app-yeetube-player)
;;; lispm-desktop-app-yeetube-player.el ends here
