;;; lispm-desktop-browser.el --- The browser, drawn as Netscape Communicator  -*- lexical-binding: t; -*-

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

;; The browser is lispm-browser, LispM's WebKit browser, which keeps the
;; tabs, the history and bookmarks, the hints and the Chrome extensions.
;; This file makes it an application on the desktop (see
;; lispm-desktop-apps.el) with its own workspace and menus, and draws its
;; window as Mac OS 9's: title bar, toolbars, address field, tabs and
;; status bar.  Requires an Emacs built with xwidgets.

;;; Code:

(require 'cl-lib)
(require 'delsel)
(require 'format-spec)
(require 'svg)
(require 'url-parse)
(require 'lispm-browser)
(require 'lispm-browser-places)
(require 'lispm-browser-extensions)
(require 'lispm-desktop-apps)
(require 'lispm-desktop-app-window)
(require 'lispm-desktop-proxy)
(require 'lispm-desktop-i18n)
(require 'lispm-desktop-look)

(declare-function xwidget-webkit-copy-selection-as-kill "xwidget" ())
(declare-function tabspaces-reset-buffer-list "tabspaces" ())
(declare-function tabspaces--current-tab-name "tabspaces" ())
(declare-function lispm-desktop-workspace-show-alone "lispm-desktop-interface" (buffer))
(declare-function lispm-desktop-workspace-enter "lispm-desktop-interface" (name &optional setup))
(declare-function lispm-desktop-main-area--windows "lispm-desktop-interface" (&optional frame))

;;;; Browser
;;
;; The embedded WebKit browser is laid out as Netscape Communicator's window
;; was on Mac OS 9, its icons drawn in the theme's colours:
;;
;;   address window  title bar     the shown page's icon and title
;;                   header line   navigation toolbar: Back, Forward,
;;                                 Reload, Home, Search, History, Stop,
;;                                 and the Netscape N, its meteors falling
;;                                 while the page loads
;;                   text line     location toolbar: Bookmarks, the page's
;;                                 icon, the address in an edit field (RET),
;;                                 then a button per pinned extension and
;;                                 the Extensions button, its menu of them all
;;                   mode line     personal toolbar: a button per bookmark
;;   page window     tab line      a bevel button per tab, then "+"
;;                   below         the page
;;                   mode line     status bar: the padlock, the progress
;;                                 bar, what the page is doing
;;
;; The address window is a real buffer, so the address is edited in place.
;; A timer keeps it in step with the page while it is not being edited.
;; The History and Bookmarks pane is lispm-desktop-browser-places.el's.
;;
;; The window is drawn in one of two ways, as the editor's is, and its zoom
;; box moves it from one to the other:
;;
;;   full screen   in the main area of a workspace of its own, under the
;;                 menu bar
;;   floating      in a child frame over the desktop, moved by its title
;;                 bar and resized from its grow box or its edges
;;
;; Its pages are buffers, so moving the window only shows them elsewhere.

(declare-function lispm-desktop-show-desktop "lispm-desktop-coherence" (&optional screen))
(declare-function xwidget-at "xwidget" (pos))
(declare-function xwidget-info "xwidget.c" (xwidget))
(declare-function xwidget-resize "xwidget.c" (xwidget new-width new-height))
(declare-function lispm-browser-set-proxy "lispm-browser-proxy" (url &optional exceptions))
(declare-function xwidget-webkit-browse-url "xwidget" (url &optional new-session))
(declare-function xwidget-webkit-back-forward-list "xwidget.c" (xwidget &optional limit))
(declare-function xwidget-webkit-goto-history "xwidget.c" (xwidget rel-pos))
(defvar xwidget-webkit-mode-map)
(declare-function lispm-ui-icon "lispm-ui-icons" (name))
(declare-function lispm-desktop-platinum-raise-window "lispm-desktop-platinum-frames" (frame))
(defvar lispm-desktop-platinum-window-title)
(defvar lispm-desktop-platinum-window-icon)
(defvar lispm-desktop-platinum-box-functions)
(defvar lispm-desktop-platinum-active-function)

(defvar lispm-desktop-workspace-shell-names)

(defconst lispm-desktop-browser-workspace-name "Browser"
  "Name of the workspace holding the embedded browser.")
(with-eval-after-load 'lispm-desktop-workspace
  (cl-pushnew lispm-desktop-browser-workspace-name
              lispm-desktop-workspace-shell-names :test #'equal))

(defconst lispm-desktop-browser-address-buffer-name " *Browser Address*"
  "Name of the address window's buffer; the leading space keeps it unlisted.")

(defun lispm-desktop-browser-workspace-p ()
  "Return non-nil when the browser workspace is selected."
  (and (bound-and-true-p tabspaces-mode)
       (equal (tabspaces--current-tab-name) lispm-desktop-browser-workspace-name)))

(defvar lispm-desktop-browser--frame nil
  "The floating browser's child frame, or nil while the browser is full screen.")

(defvar lispm-desktop-browser-floating nil
  "Non-nil when the browser opens floating over the desktop rather than full
screen.  Its zoom box, and the View menu, switch it.")


(defvar lispm-desktop-browser--navigation nil
  "What the shown tab can do, as the last sync found it:
\(:page P :back B :forward F :loading L).")

(defun lispm-desktop-browser-floating-p ()
  "Return non-nil while the browser floats in a window of its own."
  (frame-live-p lispm-desktop-browser--frame))

(defun lispm-desktop-browser--window ()
  "Return the window showing a browser tab, if any: in the floating browser,
or else in the main area of the root screen."
  (seq-find (lambda (window)
              (eq (buffer-local-value 'major-mode (window-buffer window))
                  'xwidget-webkit-mode))
            (if (lispm-desktop-browser-floating-p)
                (window-list lispm-desktop-browser--frame 'no-mini)
              (lispm-desktop-main-area--windows (lispm-desktop-apps-screen)))))

(defun lispm-desktop-browser--address-window ()
  "Return the address window: the floating browser's, or the root screen's."
  (get-buffer-window lispm-desktop-browser-address-buffer-name
                     (if (lispm-desktop-browser-floating-p)
                         lispm-desktop-browser--frame
                       (lispm-desktop-apps-screen))))

(defun lispm-desktop-browser-search ()
  "Select the location field for a search: what is typed there that is not
an address is searched for, see `lispm-browser-input-url'."
  (interactive)
  (lispm-desktop-browser-focus-address))

;;;;; Menus

(declare-function lispm-desktop-browser-show-history "lispm-desktop-browser-places" ())
(declare-function lispm-desktop-browser--bookmark-items "lispm-desktop-browser-places" ())
(declare-function lispm-desktop-browser--places-shown "lispm-desktop-browser-places" ())

(defun lispm-desktop-browser--file-items ()
  "Return the items of the browser's File menu."
  (let ((page (and (lispm-desktop-browser--window) t)))
    `((:label ,(lispm-desktop-tr "New Tab") :action lispm-browser-new-tab)
      (:label ,(lispm-desktop-tr "Open Location…") :action lispm-desktop-browser-focus-address
              :key ,(lispm-desktop-browser--key 'lispm-desktop-browser-focus-address))
      (:label ,(lispm-desktop-tr "Close Tab") :action lispm-browser-close-shown-tab :enabled ,page)
      separator
      (:label ,(lispm-desktop-tr "Open in Default Browser") :action lispm-browser-open-external :enabled ,page)
      separator
      (:label ,(lispm-desktop-tr "Quit Browser") :action lispm-browser-quit))))

(defun lispm-desktop-browser--view-items ()
  "Return the items of the browser's View menu: full screen or floating,
then reloading and stopping, as Netscape's View menu had them."
  (let ((nav lispm-desktop-browser--navigation))
    `((:label ,(lispm-desktop-tr "Full Screen") :action lispm-desktop-browser-full-screen
              :checked ,(not (lispm-desktop-browser-floating-p)))
      (:label ,(lispm-desktop-tr "Floating Window") :action lispm-desktop-browser-float
              :checked ,(lispm-desktop-browser-floating-p))
      separator
      (:label ,(lispm-desktop-tr "Reload") :action lispm-browser-reload :enabled ,(plist-get nav :page)
              :key ,(lispm-desktop-browser--key 'lispm-browser-reload))
      (:label ,(lispm-desktop-tr "Stop Loading") :action lispm-browser-stop :enabled ,(plist-get nav :loading)
              :key ,(lispm-desktop-browser--key 'lispm-browser-stop)))))

(defun lispm-desktop-browser--session-items ()
  "Return the shown tab's pages back and forward as Go menu items, the one
shown checked, as Netscape's Go menu listed the window's pages.  Only
WebKitGTK tells them; on macOS there are none."
  (when-let* (((fboundp 'xwidget-webkit-back-forward-list))
              (buffer (lispm-browser-shown-buffer))
              (xwidget (with-current-buffer buffer (xwidget-at (point-min))))
              (pages (ignore-errors (xwidget-webkit-back-forward-list xwidget 8))))
    (pcase-let ((`(,back ,here ,forward) pages))
      (mapcar (pcase-lambda (`(,index ,title ,uri))
                (list :label (truncate-string-to-width
                              (if (string-empty-p (or title "")) (or uri "") title)
                              48 nil nil "…")
                      :action (lambda ()
                                (xwidget-webkit-goto-history xwidget index)
                                (lispm-desktop-browser--sync t))
                      :checked (= index 0)))
              (append (reverse forward) (list here) back)))))

(defun lispm-desktop-browser--go-items ()
  "Return the items of the browser's Go menu: Back, Forward and Home, then
the shown tab's pages."
  (let* ((nav lispm-desktop-browser--navigation)
         (pages (lispm-desktop-browser--session-items)))
    `((:label ,(lispm-desktop-tr "Back") :action lispm-browser-back :enabled ,(plist-get nav :back)
              :key ,(lispm-desktop-browser--key 'lispm-browser-back))
      (:label ,(lispm-desktop-tr "Forward") :action lispm-browser-forward :enabled ,(plist-get nav :forward)
              :key ,(lispm-desktop-browser--key 'lispm-browser-forward))
      (:label ,(lispm-desktop-tr-in "web page" "Home") :action lispm-browser-home :enabled ,(plist-get nav :page))
      ,@(when pages (cons 'separator pages)))))

(defun lispm-desktop-browser--window-items ()
  "Return the items of the browser's Window menu: History, then a tab each,
the shown one checked, as Mac OS 9's Window menus listed an application's
windows."
  (let ((shown (lispm-browser-shown-buffer)))
    `((:label ,(lispm-desktop-tr "History") :action lispm-desktop-browser-show-history
              :checked ,(eq (lispm-desktop-browser--places-shown) 'history)
              :key ,(lispm-desktop-browser--key 'lispm-desktop-browser-show-history))
      separator
      ,@(mapcar (lambda (buffer)
                  (list :label (truncate-string-to-width (lispm-browser-title buffer) 48 nil nil "…")
                        :action (lambda () (lispm-browser-select-tab buffer))
                        :checked (eq buffer shown)))
                (lispm-browser-tabs)))))

(defun lispm-desktop-browser-menus ()
  "Return the browser's menus, for the menu bar while it is in front.
Extensions is among them where pages can run Chrome extensions."
  `((lispm-desktop-browser-file ,(lispm-desktop-tr "File") lispm-desktop-browser--file-items)
    (lispm-desktop-browser-view ,(lispm-desktop-tr "View") lispm-desktop-browser--view-items)
    (lispm-desktop-browser-go ,(lispm-desktop-tr "Go") lispm-desktop-browser--go-items)
    (lispm-desktop-browser-bookmarks ,(lispm-desktop-tr "Bookmarks") lispm-desktop-browser--bookmark-items)
    ,@(when (and (fboundp 'lispm-browser-extensions-supported-p)
                 (lispm-browser-extensions-supported-p))
        `((lispm-desktop-browser-extensions-menu ,(lispm-desktop-tr "Extensions")
                                                 lispm-browser-extensions-menu-items)))
    (lispm-desktop-browser-window ,(lispm-desktop-tr "Window") lispm-desktop-browser--window-items)))

(require 'lispm-desktop-browser-chrome "browser/lispm-desktop-browser-chrome")

;;;;; Titles
;;
;; A tab shows its page's icon, which lispm-browser fetches, and its title.
;; Until the icon is known, or when the page has none, a globe stands in.

(defun lispm-desktop-browser--no-page-title ()
  "Return the browser window's title while it shows no page: Browser, in
the language LispM speaks.  This is the address buffer's
`lispm-desktop-platinum-window-title' then."
  (lispm-desktop-tr "Browser"))

(defun lispm-desktop-browser--retitle ()
  "Name the browser window after the shown page, with the page's icon.
Each tab's window bottom is named after its page too, not after the
buffer, whose name WebKit prefixes."
  (dolist (buffer (lispm-browser-tabs))
    (with-current-buffer buffer
      (setq lispm-desktop-platinum-window-title (lispm-browser-title buffer))))
  (when-let* ((buffer (get-buffer lispm-desktop-browser-address-buffer-name)))
    (let ((shown (and (lispm-desktop-browser--window) (window-buffer (lispm-desktop-browser--window)))))
      (with-current-buffer buffer
        (setq lispm-desktop-platinum-window-title (if shown (lispm-browser-title shown)
                                                    #'lispm-desktop-browser--no-page-title)
              lispm-desktop-platinum-window-icon (or (and shown (lispm-browser-favicon shown))
                                (lispm-ui-icon "globe")))))))

(defun lispm-desktop-browser--redraw-tabs ()
  "Redraw the browser window's title bar and tabs, leaving the address alone."
  (lispm-desktop-browser--retitle)
  (when-let* ((window (or (lispm-desktop-browser--address-window) (lispm-desktop-browser--window))))
    (lispm-desktop-platinum-redraw-title-bars (window-frame window))))

;;;;; Tabs

(defun lispm-desktop-browser--tab-line ()
  "Return the row of tabs atop the page: a tab per page, then + for a new one.
The tabs are Mac OS 9's, the shown page's in front.  Each shows a cross
closing it, then its page's icon before its title, or the globe until the
icon is known and when the page has none.  A middle click closes a tab
too."
  (let ((shown (and (lispm-desktop-browser--window) (window-buffer (lispm-desktop-browser--window)))))
    (lispm-desktop-platinum-tabs
     (append
      (mapcar (lambda (buffer)
                (let ((close (lispm-browser-tab-command #'lispm-browser-close-tab buffer))
                      (map (lispm-browser-tab-keymap
                            (lispm-browser-tab-command #'lispm-browser-select-tab buffer))))
                  (keymap-set map "<tab-line> <down-mouse-2>" #'ignore)
                  (keymap-set map "<tab-line> <mouse-2>" close)
                  (list (concat (or (lispm-browser-favicon buffer) (lispm-ui-icon "globe"))
                                " "
                                (truncate-string-to-width (lispm-browser-title buffer)
                                                          lispm-browser-tab-width nil nil "…"))
                        (eq buffer shown)
                        :close close
                        'keymap map
                        'help-echo (or (lispm-browser-uri buffer) (lispm-desktop-tr "Show this tab"))
                        'pointer 'arrow)))
              (lispm-browser-tabs))
      (list (list "+" nil 'keymap (lispm-browser-tab-keymap #'lispm-browser-new-tab)
                  'help-echo (lispm-desktop-tr "New tab") 'pointer 'arrow)))
     (- (window-pixel-width) (window-right-divider-width) (window-scroll-bar-width)))))

(declare-function lispm-desktop-show "lispm-desktop-surface" (&optional window))
(declare-function lispm-desktop-empty-buffer "lispm-desktop-surface" ())
(declare-function lispm-desktop--new-tab-empty "lispm-desktop-surface" ())
(declare-function lispm-desktop--select-tab "lispm-desktop-surface" (&optional frame))
(declare-function lispm-desktop-editor-hide "lispm-desktop-editor" ())
(declare-function lispm-desktop-editor-floating-p "lispm-desktop-editor" ())
(defvar lispm-desktop-activate-hook)

(declare-function lispm-desktop-activate "lispm-desktop-surface" ())

(defun lispm-desktop-browser--before-quit ()
  "Close the browser's window as it quits, remembering where it floated.
This is on `lispm-browser-before-quit-hook'."
  (when-let* ((address (lispm-desktop-browser--address-window)))
    (unless (lispm-desktop-browser-floating-p)
      (delete-window address)))
  (lispm-desktop-browser--delete-frame))

(defun lispm-desktop-browser--quit ()
  "Bring the desktop in front once the browser quit, and close its
workspace; it opens again full screen or floating, as it was.  The
desktop stays behind when another application came in front: the window
behind the floating browser took the keyboard, see
`lispm-desktop-apps-focus-after'.  This is on `lispm-browser-quit-hook'."
  (when-let* ((address (get-buffer lispm-desktop-browser-address-buffer-name)))
    (kill-buffer address))
  ;; With the desktop hidden, the windows left out keep the screen.
  (when (and (eq (lispm-desktop-apps-frontmost) 'browser) (not (lispm-desktop-apps-hidden-p)))
    (lispm-desktop-activate))
  (lispm-desktop-browser--close-workspace))

;;;;; Layout and synchronisation

(defvar lispm-desktop-browser--sync-timer nil
  "Repeating timer keeping the address window in step with the page.")

(defvar lispm-desktop-browser--synced-state nil
  "Address, tab titles, shown tab and what it can do at the last sync.")


(defun lispm-desktop-browser--state ()
  "Return what the address window shows: the address, tab titles, shown tab.
What the shown tab can do is included, see
`lispm-desktop-browser--navigation': a finished load redraws the tab line,
whose page icons are looked up once a page has loaded, and the toolbar, whose
buttons it enables."
  (let ((shown (lispm-browser-shown-buffer)))
    (list (lispm-browser-uri)
          (mapcar #'buffer-name (lispm-browser-tabs))
          shown
          (lispm-browser-navigation-state))))

(defun lispm-desktop-browser--sync (&optional force)
  "Show the current page's address and tabs in the address window.
Nothing is redrawn unless the state of `lispm-desktop-browser--state' changed,
or FORCE: the page is never redisplayed by an idle tick, which could drop a
click in progress.  The address follows the page unless it was edited: an
edited address is kept while the page stays put, and while it is being typed
even when the page moves; FORCE, as navigation and switching tabs pass, always
shows the page's address.  The timer stops once no address window is left."
  (if-let* ((address (lispm-desktop-browser--address-window)))
      (let* ((state (lispm-desktop-browser--state))
             (moved (not (equal (car state) (car lispm-desktop-browser--synced-state))))
             (edited (buffer-local-value 'lispm-desktop-browser--address-edited
                                         (window-buffer address))))
        (when (or force (not (equal state lispm-desktop-browser--synced-state)))
          (setq lispm-desktop-browser--synced-state state
                lispm-desktop-browser--navigation (nth 3 state))
          (when (and (plist-get lispm-desktop-browser--navigation :loading)
                     (not lispm-desktop-browser--throbber-timer))
            (setq lispm-desktop-browser--throbber-timer
                  (run-with-timer 0 0.12 #'lispm-desktop-browser--turn-throbber)))
          (lispm-desktop-browser--redraw-tabs)
          (when (or force (not edited)
                    (and moved (not (eq address (selected-window)))))
            (lispm-desktop-browser--render-address (car state)))
          (with-current-buffer (window-buffer address)
            (force-mode-line-update))
          (when-let* ((page (lispm-desktop-browser--window)))
            (lispm-desktop-browser--fit-window-xwidget page))))
    (when lispm-desktop-browser--sync-timer
      (cancel-timer lispm-desktop-browser--sync-timer)
      (setq lispm-desktop-browser--sync-timer nil))))

(defvar lispm-desktop-browser--resizing-xwidget nil
  "Non-nil while `lispm-desktop-browser--fit-window-xwidget' resizes a view.")

(defun lispm-desktop-browser--fit-window-xwidget (window)
  "Size the WebKit view in WINDOW to WINDOW's inside pixel edges.
Emacs's `xwidget.el' registers `xwidget-webkit-adjust-size-in-frame' under
`(eval-after-load \\='xwidget-webkit-mode ...)', a feature never provided, and
on macOS SDK 14+ AppKit no longer clips `XwWebView' to `XvWindow': a view kept
at the unsplit frame height overflows over the bottom mode line, hiding the
status bar, grow box, and Genera's `[Select]', `[Bury]' and `[Kill]' placards."
  (when (and (not lispm-desktop-browser--resizing-xwidget)
             (window-live-p window)
             (fboundp 'xwidget-at)
             (fboundp 'xwidget-resize)
             (fboundp 'xwidget-info)
             (eq (buffer-local-value 'major-mode (window-buffer window))
                 'xwidget-webkit-mode))
    (with-current-buffer (window-buffer window)
      (when-let* ((xwidget (xwidget-at (point-min)))
                  (info (xwidget-info xwidget))
                  (edges (window-inside-pixel-edges window))
                  (width (- (nth 2 edges) (nth 0 edges)))
                  (height (- (nth 3 edges) (nth 1 edges))))
        (when (and (> width 0) (> height 0)
                   (or (/= (aref info 2) width)
                       (/= (aref info 3) height)))
          (let ((lispm-desktop-browser--resizing-xwidget t))
            (xwidget-resize xwidget width height)))))))

(defun lispm-desktop-browser--fit-xwidgets (&optional frame-or-window)
  "Fit WebKit views in FRAME-OR-WINDOW (or the selected frame) to their windows."
  (cond
   ((windowp frame-or-window)
    (lispm-desktop-browser--fit-window-xwidget frame-or-window))
   (t
    (let ((frame (if (framep frame-or-window) frame-or-window (selected-frame))))
      (when (frame-live-p frame)
        (dolist (window (window-list frame 'no-mini))
          (lispm-desktop-browser--fit-window-xwidget window)))))))

(defun lispm-desktop-browser--fit-address ()
  "Fit the address window to its title bar, toolbar and address line.
They are taller than text lines, so the window is fitted in pixels, then
kept so: a frame growing, as on a tall screen, gives its height to the
page, never to the toolbars."
  (when-let* ((address (lispm-desktop-browser--address-window)))
    (let ((window-resize-pixelwise t))
      (fit-window-to-buffer address nil nil nil nil t))
    (when-let* ((page (lispm-desktop-browser--window)))
      (lispm-desktop-browser--fit-window-xwidget page))))

(defun lispm-desktop-browser--refit-address (window)
  "Fit the address WINDOW to its toolbars again once its size changed, as
a frame growing or shrinking changes it, unless it is alone in its frame,
as in a rolled-up browser.  This is a buffer-local
`window-size-change-functions' function."
  (unless (frame-root-window-p window)
    (when (buffer-live-p (window-buffer window))
      (with-current-buffer (window-buffer window)
        (lispm-desktop-browser--draw-field)))
    (let ((window-resize-pixelwise t))
      (fit-window-to-buffer window nil nil nil nil t))
    (when-let* ((page (lispm-desktop-browser--window)))
      (lispm-desktop-browser--fit-window-xwidget page))))

(defun lispm-desktop-browser--ensure-layout ()
  "Put the address window above the browser window, once, and keep it synced.
The address window is fitted to its lines, see
`lispm-desktop-browser--fit-address'."
  (when-let* ((window (lispm-desktop-browser--window)))
    (with-current-buffer (lispm-desktop-browser--address-buffer)
      (setq lispm-desktop-platinum-box-functions (lispm-desktop-browser--boxes)))
    (unless (lispm-desktop-browser--address-window)
      (let* ((window-min-height 1)
             (address (split-window window -2 'above)))
        (set-window-buffer address (lispm-desktop-browser--address-buffer))
        (set-window-parameter address 'lispm-desktop-chrome t)
        (set-window-dedicated-p address t)))
    ;; The address window wears the browser window's title bar, active
    ;; while the page is.
    (set-window-parameter (lispm-desktop-browser--address-window) 'lispm-desktop-platinum-title-for window)
    (lispm-desktop-browser--sync t)
    ;; A new window's lines are measured right only once it was drawn, so
    ;; it is fitted again after the next redisplay.
    (lispm-desktop-browser--fit-address)
    (run-at-time 0 nil #'lispm-desktop-browser--fit-address)
    (unless lispm-desktop-browser--sync-timer
      (setq lispm-desktop-browser--sync-timer (run-with-timer 0.7 0.7 #'lispm-desktop-browser--sync-tick)))))

(defun lispm-desktop-browser--sync-tick ()
  "Sync the address window, see `lispm-desktop-browser--sync', unless its
frame is out of sight: the page is synced again when it shows, and the
tick stops once no address window is left."
  (let ((address (lispm-desktop-browser--address-window)))
    (unless (and address (not (eq (frame-visible-p (window-frame address)) t)))
      (lispm-desktop-browser--sync))))

(defun lispm-desktop-browser-show ()
  "Show the browser, full screen or floating as it was last, with the most
recent tab, opening `lispm-browser-home-url' when there is no tab.  The
desktop's Browser icon runs this, and the browser comes in front."
  (interactive)
  ;; With the desktop hidden, in looks where applications float over the
  ;; root screen, while already floating, or when invoked from a floating
  ;; child frame (such as Control Panel during OAuth sign-in), float the
  ;; browser in its own window so open floating apps stay visible and no
  ;; dialog buffer is split.
  (if (or lispm-desktop-browser-floating
          (lispm-desktop-browser-floating-p)
          (lispm-desktop-apps-hidden-p)
          (lispm-desktop-apps-floating-look-p)
          (and (frame-parent (selected-frame))
               (not (lispm-desktop-browser-workspace-p))))
      (lispm-desktop-browser--show-floating)
    (lispm-desktop-browser--show-full-screen))
  (force-mode-line-update t))

(defun lispm-desktop-browser--show-full-screen (&optional shown)
  "Show the browser in its workspace, SHOWN or its first tab in the main area
under the address window.  The floating editor, whose window would cover
the page, is hidden.  The workspace starts on the desktop's bare colour,
not the editor's start page, which a document there would take for the
editor's own; it is shown in place, see `lispm-desktop-show-in-new-tab', so
no session of the workspace left comes along."
  (when (fboundp 'lispm-desktop-editor-hide)
    (lispm-desktop-editor-hide))
  (let ((screen (lispm-desktop-apps-screen)))
    (when (frame-live-p screen)
      (select-frame-set-input-focus screen))
    (with-selected-frame (if (frame-live-p screen) screen (selected-frame))
      (lispm-desktop-apps-set-frontmost 'browser)
      (let* ((fresh (let ((tab-bar-new-tab-choice #'lispm-desktop--new-tab-empty))
                      (lispm-desktop-workspace-enter lispm-desktop-browser-workspace-name)))
             (browser (or shown (car (lispm-browser-tabs)))))
        (cond ((and browser fresh) (lispm-desktop-workspace-show-alone browser))
              (browser (unless (get-buffer-window browser (selected-frame))
                         (select-window (lispm-desktop-platinum-main-window (selected-frame)))
                         (pop-to-buffer-same-window browser)))
              (t (select-window (lispm-desktop-platinum-main-window (selected-frame)))
                 (xwidget-webkit-browse-url lispm-browser-home-url t)
                 (when fresh (tabspaces-reset-buffer-list))))
        (lispm-desktop-browser--ensure-layout)))))

(defun lispm-desktop-browser--default-geometry (screen)
  "Return where the browser floats first: nearly all of SCREEN under its menu
bar, or most of the monitor's work area when SCREEN is hidden."
  (if-let* (((frame-live-p screen))
            ((lispm-desktop-apps-hidden-p screen))
            (workarea (frame-monitor-workarea screen)))
      (pcase-let* ((`(,wx ,wy ,ww ,wh) workarea)
                   (`(,ox . ,oy) (lispm-desktop-apps--screen-origin screen))
                   (margin-x (round (* ww 0.04)))
                   (margin-y (round (* wh 0.04))))
        (list (- (+ wx margin-x) ox)
              (- (+ wy margin-y) oy)
              (- ww (* 2 margin-x))
              (- wh (* 2 margin-y))))
    (let* ((width (frame-inner-width screen))
           (height (frame-inner-height screen))
           (top (+ (lispm-desktop-app-window-menu-bar-height screen) 8))
           (left (round (* width 0.015))))
      (list left top (- width (* 2 left)) (- height top 24)))))

(defun lispm-desktop-browser--roll (_frame)
  "Leave the floating browser, selected, its address window alone, and
return that window's height, its title bar and toolbars: the browser
rolls up to it.  Without the address window, return nil."
  (when-let* ((address (lispm-desktop-browser--address-window)))
    (let ((height (window-pixel-height address))
          (ignore-window-parameters t))
      (delete-other-windows address)
      height)))

(defun lispm-desktop-browser--hidden-by (app)
  "Return non-nil when the floating browser hides from APP in front: the
full-screen editor, whose workspace it would cover."
  (and (eq app 'editor) (lispm-desktop-apps-full-screen-p app)))

(lispm-desktop-app-window-define 'browser
  :name (lispm-desktop-tr-noop "Browser") :geometry #'lispm-desktop-browser--default-geometry
  :roll #'lispm-desktop-browser--roll :hidden-by #'lispm-desktop-browser--hidden-by)

(defconst lispm-desktop-browser--min-width 720
  "Minimum usable pixel width when opening the floating browser.")

(defconst lispm-desktop-browser--min-height 520
  "Minimum usable pixel height when opening the floating browser.")

(defun lispm-desktop-browser--usable-geometry-p (place screen)
  "Return non-nil when PLACE is large enough for a browser window on SCREEN."
  (pcase-let* ((`(,_ ,_ ,width ,height) place)
               (`(,_ ,_ ,def-w ,def-h) (lispm-desktop-browser--default-geometry screen))
               (min-w (min lispm-desktop-browser--min-width def-w))
               (min-h (min lispm-desktop-browser--min-height def-h)))
    (and (numberp width) (numberp height)
         (>= width min-w) (>= height min-h))))

(defun lispm-desktop-browser--ensure-usable-size (frame screen)
  "Expand floating browser FRAME to default geometry when too small on SCREEN."
  (when (and (frame-live-p frame)
             (not (lispm-desktop-tty-p screen))
             (not (lispm-desktop-browser--usable-geometry-p
                   (lispm-desktop-apps--geometry frame) screen)))
    (lispm-desktop-apps-apply-window-geometry
     frame (lispm-desktop-browser--default-geometry screen))))

(defun lispm-desktop-browser--make-frame (screen)
  "Return the floating browser's child frame of SCREEN, not yet shown, on the
empty buffer until a page shows in it."
  (when-let* ((saved (alist-get 'browser lispm-desktop-app-window--geometry))
              ((not (lispm-desktop-tty-p screen)))
              ((not (lispm-desktop-browser--usable-geometry-p saved screen))))
    (setq lispm-desktop-app-window--geometry
          (assq-delete-all 'browser lispm-desktop-app-window--geometry)))
  (with-current-buffer (lispm-desktop-empty-buffer)
    (lispm-desktop-app-window-make-frame 'browser screen)))

(defun lispm-desktop-browser--show-floating (&optional shown)
  "Show the browser floating over the desktop, SHOWN or its first tab in its
window, the window made when missing.  The floating windows left over the
desktop show with it."
  (let ((screen (lispm-desktop-apps-screen))
        (browser (or shown (car (lispm-browser-tabs)))))
    (unless (lispm-desktop-apps-hidden-p screen)
      (with-selected-frame screen
        (lispm-desktop--select-tab))
      (run-hooks 'lispm-desktop-activate-hook))
    (unless (lispm-desktop-browser-floating-p)
      (setq lispm-desktop-browser--frame (lispm-desktop-browser--make-frame screen)))
    (lispm-desktop-browser--unshade)
    (lispm-desktop-browser--ensure-usable-size lispm-desktop-browser--frame screen)
    (lispm-desktop-apps-show-window lispm-desktop-browser--frame)
    (lispm-desktop-browser--ensure-usable-size lispm-desktop-browser--frame screen)
    (lispm-desktop-platinum-raise-window lispm-desktop-browser--frame)
    (with-selected-frame lispm-desktop-browser--frame
      (let ((target (or (lispm-desktop-browser--window)
                        (let ((first (frame-first-window)))
                          (if (window-dedicated-p first)
                              (split-window first nil 'below)
                            first)))))
        (cond ((lispm-desktop-browser--window)
               (when shown (set-window-buffer (lispm-desktop-browser--window) shown)))
              (browser (set-window-buffer target browser))
              (t (select-window target)
                 (xwidget-webkit-browse-url lispm-browser-home-url t))))
      (lispm-desktop-browser--ensure-layout)
      (lispm-desktop-browser--fit-address)
      (lispm-desktop-browser--fit-xwidgets lispm-desktop-browser--frame))
    (select-frame-set-input-focus lispm-desktop-browser--frame)
    (select-window (or (lispm-desktop-browser--window) (frame-first-window lispm-desktop-browser--frame)))
    (lispm-desktop-apps-set-frontmost 'browser)))

(defun lispm-desktop-browser--delete-frame (&optional full-screen)
  "Delete the floating browser's window, remembering where it was.  The
keyboard it had goes to the window behind it, see
`lispm-desktop-apps-focus-after', or with FULL-SCREEN, the browser going
full screen, to the screen."
  (when (lispm-desktop-browser-floating-p)
    (let ((frame lispm-desktop-browser--frame))
      (lispm-desktop-browser--unshade)
      (lispm-desktop-app-window-release frame)
      (setq lispm-desktop-browser--frame nil)
      (when (lispm-desktop-app-window-keyboard-p frame)
        (if full-screen
            (select-frame-set-input-focus (lispm-desktop-apps-window-screen frame))
          (lispm-desktop-apps-focus-after frame)))
      (delete-frame frame))))

(defun lispm-desktop-browser--close-workspace ()
  "Close the full-screen browser's workspace, the desktop's in front instead."
  (when-let* ((screen (lispm-desktop-apps-screen))
              ((with-selected-frame screen
                 (tab-bar--tab-index-by-name lispm-desktop-browser-workspace-name))))
    (with-selected-frame screen
      (when (lispm-desktop-browser-workspace-p)
        (lispm-desktop--select-tab))
      (tab-bar-close-tab (1+ (tab-bar--tab-index-by-name lispm-desktop-browser-workspace-name))))))

(defun lispm-desktop-browser-float ()
  "Float the browser in a window of its own over the desktop."
  (interactive)
  (setq lispm-desktop-browser-floating t)
  (unless (lispm-desktop-browser-floating-p)
    (let ((shown (and (lispm-desktop-browser--window) (window-buffer (lispm-desktop-browser--window)))))
      (lispm-desktop-browser--close-workspace)
      (lispm-desktop-browser--show-floating shown))))

(defun lispm-desktop-browser-full-screen ()
  "Bring the floating browser back to full screen, under the menu bar."
  (interactive)
  (setq lispm-desktop-browser-floating nil)
  ;; Full screen is the desktop's: it shows first.
  (when (and (lispm-desktop-apps-hidden-p) (fboundp 'lispm-desktop-show-desktop))
    (lispm-desktop-show-desktop))
  (when (lispm-desktop-browser-floating-p)
    (let ((shown (and (lispm-desktop-browser--window) (window-buffer (lispm-desktop-browser--window)))))
      (lispm-desktop-browser--delete-frame t)
      (lispm-desktop-browser--show-full-screen shown))))

(defun lispm-desktop-browser-toggle-floating ()
  "Move the browser between full screen and a floating window, as its zoom
box does."
  (interactive)
  (if (lispm-desktop-browser-floating-p) (lispm-desktop-browser-full-screen) (lispm-desktop-browser-float)))

(defun lispm-desktop-browser--unshade ()
  "Roll the floating browser down again, when it is rolled up."
  (when (lispm-desktop-browser-floating-p)
    (lispm-desktop-app-window-roll-down lispm-desktop-browser--frame)))

(defun lispm-desktop-browser-shade ()
  "Roll the floating browser up to its title bar and toolbar, or down
again, as Mac OS 9 rolled a window up into its title bar."
  (interactive)
  (when (lispm-desktop-browser-floating-p)
    (lispm-desktop-app-window-toggle-roll lispm-desktop-browser--frame)))

(defun lispm-desktop-browser ()
  "Switch to the browser, or back to the previous workspace when its
full-screen workspace is in front; see `lispm-desktop-browser-show'."
  (interactive)
  (if (lispm-desktop-browser-workspace-p)
      (progn (tab-bar-switch-to-recent-tab)
             (force-mode-line-update t))
    (lispm-desktop-browser-show)))

(defun lispm-desktop-browser--setup ()
  "Draw a new tab's page in the browser window: its tabs on Mac OS 9's,
its status bar Netscape's.  Its title bar is the address window's, which
stands at the top of the browser, so the page shows neither a title bar of
its own nor WebKit's title line.  This is on `lispm-browser-tab-hook'."
  ;; The browser window's title bar is the address window's, above the
  ;; toolbar; the page's own top line holds the tabs, and WebKit's title
  ;; line would only repeat the title.
  (setq-local tab-line-format '(:eval (lispm-desktop-browser--tab-line))
              header-line-format nil
              ;; The bottom edge is Netscape's status bar.
              lispm-desktop-platinum-info #'lispm-desktop-browser--status
              lispm-desktop-platinum-active-function #'lispm-desktop-browser--active-p)
  ;; The title bar above lights and dims with the page.
  (add-hook 'window-selection-change-functions
            (lambda (window)
              (when (window-live-p window)
                (lispm-desktop-platinum-redraw-title-bars (window-frame window))))
            nil t)
  ;; The unified copy and paste keys act on the page's selection and its
  ;; focused field, not on the buffer, which holds only the view.
  (setq-local lispm-desktop-copy-function #'xwidget-webkit-copy-selection-as-kill
              lispm-desktop-paste-function #'lispm-browser-paste))

(defun lispm-desktop-browser--on-workspace-select (&rest _)
  "Resume address synchronisation when the browser workspace is selected."
  (when (lispm-desktop-browser-workspace-p)
    (lispm-desktop-browser--ensure-layout)))

;;;;; Setup

;; Names the desktop's browser had before it became lispm-browser.
(define-obsolete-variable-alias 'lispm-desktop-browser-home-url 'lispm-browser-home-url "0.2")
(define-obsolete-variable-alias 'lispm-desktop-xwidget-search-url 'lispm-browser-search-url "0.2")
(define-obsolete-variable-alias 'lispm-desktop-browser-history-file 'lispm-browser-history-file "0.2")
(define-obsolete-variable-alias 'lispm-desktop-browser-history-size 'lispm-browser-history-size "0.2")
(define-obsolete-variable-alias 'lispm-desktop-browser-hint-characters 'lispm-browser-hint-characters "0.2")
(define-obsolete-variable-alias 'lispm-desktop-browser-extensions-enabled
  'lispm-browser-extensions-enabled "0.2")
(define-obsolete-variable-alias 'lispm-desktop-browser-extensions-directory
  'lispm-browser-extensions-directory "0.2")

(defun lispm-desktop-browser--adopt-old-files ()
  "Give lispm-browser the history and the extensions the desktop's browser
kept under their old names, once: each is moved to its new name unless
something is there already."
  (pcase-dolist (`(,old . ,new)
                 `((,(locate-user-emacs-file "lispm-desktop-browser-history.eld")
                    . ,lispm-browser-history-file)
                   (,(locate-user-emacs-file "lispm-desktop-browser-extensions/")
                    . ,lispm-browser-extensions-directory)))
    (when (and (file-exists-p old) (not (file-exists-p new)))
      (ignore-errors
        (make-directory (file-name-directory (directory-file-name new)) t)
        (rename-file (directory-file-name old) (directory-file-name new))))))

(defun lispm-desktop-browser--raise ()
  "Bring the browser in front, unless it is.
This is `lispm-browser-raise-function' on the desktop."
  (unless (and (eq (lispm-desktop-apps-frontmost) 'browser)
               (or (not (lispm-desktop-browser-floating-p))
                   (frame-visible-p lispm-desktop-browser--frame)))
    (lispm-desktop-browser-show)))

(defun lispm-desktop-browser--sync-now ()
  "Show the page's address and tabs at once, see `lispm-desktop-browser--sync'."
  (lispm-desktop-browser--sync t))

(defvar lispm-browser-clipboard-function)

(defun lispm-desktop-browser--scroll-bar (buffer)
  "Say no scroll bar for BUFFER, a page, which scrolls itself.
This is one of `lispm-desktop-platinum-scroll-bar-functions'."
  (and (provided-mode-derived-p (buffer-local-value 'major-mode buffer) 'xwidget-webkit-mode) 'no))

(defun lispm-desktop-browser--follow-proxy (url hosts)
  "Send the browser's pages through the proxy at URL, HOSTS directly, as
LispM's other connections go; directly when URL is nil.
This is a `lispm-desktop-proxy-change-functions' function.  A browser
older than its proxy is left as it is."
  (when (require 'lispm-browser-proxy nil t)
    (lispm-browser-set-proxy url hosts)))

(defun lispm-desktop-setup-browser ()
  "Set lispm-browser up as the desktop's browser, drawn as Netscape's.
Its pages take the desktop's keys, and \\`C-c x' prefixes its commands."
  (lispm-desktop-browser--adopt-old-files)
  (setq lispm-browser-window-function #'lispm-desktop-browser--window
        lispm-browser-tab-window-function #'lispm-desktop-platinum-main-window
        lispm-browser-show-function #'lispm-desktop-browser-show
        lispm-browser-raise-function #'lispm-desktop-browser--raise
        lispm-browser-clipboard-function #'lispm-desktop-clipboard-text
        browse-url-browser-function #'lispm-browser-browse-url
        browse-url-secondary-browser-function #'browse-url-default-browser)
  (add-hook 'lispm-browser-tab-hook #'lispm-desktop-browser--setup)
  (add-hook 'lispm-desktop-platinum-scroll-bar-functions #'lispm-desktop-browser--scroll-bar)
  (add-hook 'window-size-change-functions #'lispm-desktop-browser--fit-xwidgets)
  (add-hook 'window-buffer-change-functions #'lispm-desktop-browser--fit-xwidgets)
  (add-hook 'lispm-browser-change-hook #'lispm-desktop-browser--sync-now)
  ;; The address line's words, in the language now spoken.
  (add-hook 'lispm-desktop-language-changed-hook #'lispm-desktop-browser--sync-now)
  (add-hook 'lispm-browser-redraw-hook #'lispm-desktop-browser--retitle)
  (add-hook 'lispm-browser-before-quit-hook #'lispm-desktop-browser--before-quit)
  ;; The extension buttons on the location toolbar.
  (setq lispm-browser-extensions-anchor-function #'lispm-desktop-browser--extension-anchor)
  (add-hook 'lispm-browser-extensions-changed-hook #'lispm-desktop-browser--redraw-extensions)
  (add-hook 'lispm-browser-quit-hook #'lispm-desktop-browser--quit)
  ;; Its pages go through LispM's proxy, as its other connections do.
  (add-hook 'lispm-desktop-proxy-change-functions #'lispm-desktop-browser--follow-proxy)
  (lispm-desktop-browser--follow-proxy (lispm-desktop-proxy-url) (lispm-desktop-proxy-direct-hosts))
  ;; After the workspace's own functions, which run first.
  (add-hook 'tab-bar-tab-post-select-functions #'lispm-desktop-browser--on-workspace-select 90)
  (with-eval-after-load 'xwidget
    (lispm-desktop-browser-bind-keys xwidget-webkit-mode-map)
    ;; C-y pastes into the page, which the buffer's text is not, and
    ;; Command-W closes the tab, as in the Finder's and Control Panels'
    ;; windows; in the location field M-w copies, as in Emacs.
    (keymap-set xwidget-webkit-mode-map "C-y" #'lispm-desktop-paste)
    (keymap-set xwidget-webkit-mode-map "M-w" #'lispm-browser-close-shown-tab))
  (keymap-global-set "C-c x b" #'lispm-browser-browse-url)
  (keymap-global-set "C-c x s" #'lispm-browser-web-search)
  (keymap-global-set "C-c x u" #'lispm-browser-open-url-at-point)
  (lispm-browser-setup 'none))

(provide 'lispm-desktop-browser)
;;; lispm-desktop-browser.el ends here
