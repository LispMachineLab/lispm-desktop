;;; lispm-desktop-test-stickies-and-chat.el --- Stickies and chat tests  -*- lexical-binding: t; -*-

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

;; Loaded by lispm-desktop-test.el after the shared fixtures.

;;; Code:

;;;; Stickies

(defconst lispm-desktop-test--stickies-yellow '("#FFFF99" "#FFCC00" "#FF9900")
  "Stickies' yellow: paper, edge and ink.")

(ert-deftest lispm-desktop-test-app-stickies-title-bar ()
  "The front note's title bar is Mac OS 9.0.4's Stickies', pixel for pixel:
pinstripes of every other pixel in the edge colour, the close box five
pixels in from the left edge and the zoom box from the right, two pixels
down; another note's is plain paper, lit along its top."
  (let* ((width 102)
         (svg (lispm-desktop-app-stickies-draw-title-bar lispm-desktop-test--stickies-yellow width 10 t))
         (inactive (lispm-desktop-app-stickies-draw-title-bar lispm-desktop-test--stickies-yellow width 10 nil)))
    (cl-flet ((at (x y) (lispm-desktop-test--pixel svg x y)))
      (should (equal (list (at 0 0) (at 50 0) (at 0 5) (at (1- width) 5)) (make-list 4 "#FFCC00")))
      ;; The pinstripes.
      (should (equal (list (at 1 1) (at 2 1) (at 1 2) (at 2 2) (at 50 9) (at 51 9))
                     '("#FFCC00" "#FFFF99" "#FFFF99" "#FFCC00" "#FFFF99" "#FFCC00")))
      ;; The close box, from column 5 to 11, rows 2 to 8.
      (should (equal (mapcar (lambda (x) (at x 2)) '(5 6 10 11 12))
                     '("#FFFF99" "#FFFF99" "#FFFF99" "#FF9900" "#FFCC00")))
      (should (equal (mapcar (lambda (x) (at x 3)) '(5 6 9 10 11))
                     '("#FFFF99" "#FF9900" "#FF9900" "#FFFF99" "#FF9900")))
      (should (equal (mapcar (lambda (y) (at 6 y)) '(4 6 7)) '("#FF9900" "#FF9900" "#FFFF99")))
      (should (equal (mapcar (lambda (x) (at x 8)) '(4 5 11)) '("#FFCC00" "#FF9900" "#FF9900")))
      ;; The zoom box, its diagonal and its right and bottom lines.
      (let ((right (- width 6)))
        (should (equal (mapcar (lambda (y) (at right y)) '(2 5 8)) (make-list 3 "#FF9900")))
        (should (equal (list (at (- width 8) 3) (at (- width 9) 4) (at (- width 10) 5) (at (- width 11) 6))
                       (make-list 4 "#FF9900")))
        (should (equal (list (at (- width 12) 8) (at (- width 12) 7) (at (- width 7) 3))
                       '("#FF9900" "#FFFF99" "#FFFF99")))))
    (cl-flet ((at (x y) (lispm-desktop-test--pixel inactive x y)))
      (should (equal (list (at 1 0) (at 50 0) (at 8 3) (at 50 5) (at (1- width) 5) (at 0 5))
                     '("#FFFFFF" "#FFFFFF" "#FFFF99" "#FFFF99" "#FFCC00" "#FFCC00"))))))

(ert-deftest lispm-desktop-test-app-stickies-boxes-clear-of-resize-corners ()
  "On macOS, which resizes an undecorated frame from a square at each
corner, a note's boxes stand past the squares whose rows they cross, so a
press reaches them: the top ones, and on a note rolled up the bottom ones
too; elsewhere they stand where Stickies drew them."
  (let ((width 160)
        (height 160))
    (cl-letf (((symbol-function 'framep) (lambda (_) 'ns))
              ((symbol-function 'frame-parameter) (lambda (_ parameter) (eq parameter 'undecorated)))
              ((symbol-function 'frame-pixel-height) (lambda (_) height)))
      (should (equal (lispm-desktop-app-stickies--box-insets 'note 10) '(12 . 12)))
      (setq height 17)
      (should (equal (lispm-desktop-app-stickies--box-insets 'note 17) '(12 . 15))))
    (cl-letf (((symbol-function 'framep) (lambda (_) 'x))
              ((symbol-function 'frame-pixel-height) (lambda (_) 17)))
      (should (equal (lispm-desktop-app-stickies--box-insets 'note 17) '(5 . 5))))
    (let ((svg (lispm-desktop-app-stickies-draw-title-bar lispm-desktop-test--stickies-yellow width 10 t
                                                          nil nil '(12 . 12))))
      (cl-flet ((at (x y) (lispm-desktop-test--pixel svg x y)))
        ;; The close box from column 12, the zoom box to column width - 13.
        (should (equal (list (at 13 3) (at 18 2) (at 12 8) (at 11 7))
                       '("#FF9900" "#FF9900" "#FF9900" "#FFCC00")))
        (should (equal (list (at (- width 13) 2) (at (- width 19) 8) (at (- width 12) 8))
                       '("#FF9900" "#FF9900" "#FFCC00")))))))

(ert-deftest lispm-desktop-test-app-stickies-rolled-note-made-taller ()
  "A note rolled up that the window system makes taller, as macOS does when
its edge is dragged, is rolled down; its own sizes, rolled up or down,
reported late, are not taken so."
  (let ((rolled-down 0)
        (height nil))
    (cl-letf (((symbol-function 'window-frame) (lambda (_) 'note))
              ((symbol-function 'lispm-desktop-app-window-rolled-p) #'always)
              ((symbol-function 'lispm-desktop-platinum-rolled-up-height) (lambda (_) 144))
              ((symbol-function 'lispm-desktop-app-stickies--rolled-height) (lambda (_) 17))
              ((symbol-function 'frame-text-height) (lambda (_) height))
              ((symbol-function 'lispm-desktop-app-window-roll-down) (lambda (_) (cl-incf rolled-down)))
              ((symbol-function 'lispm-desktop-app-stickies--remember) #'ignore))
      (dolist (h '(17 144))
        (setq height h)
        (lispm-desktop-app-stickies--resized 'window))
      (should (= rolled-down 0))
      (setq height 119)
      (lispm-desktop-app-stickies--resized 'window)
      (should (= rolled-down 1)))))

(ert-deftest lispm-desktop-test-app-stickies-bottom ()
  "The front note's bottom shows Stickies' grow box over the corner, its
edges in ink; another note's is paper over the edge."
  (let* ((gray '("#EEEEEE" "#BBBBBB" "#777777"))
         (svg (lispm-desktop-app-stickies-draw-bottom gray 100 t))
         (inactive (lispm-desktop-app-stickies-draw-bottom gray 100 nil)))
    (cl-flet ((at (x y) (lispm-desktop-test--pixel svg x y)))
      (should (equal (list (at 0 3) (at 50 3) (at 50 7)) '("#BBBBBB" "#EEEEEE" "#BBBBBB")))
      (should (equal (mapcar (lambda (x) (at x 0)) '(95 96 99)) '("#EEEEEE" "#777777" "#777777")))
      (should (equal (mapcar (lambda (x) (at x 4)) '(92 96 97 99)) '("#777777" "#777777" "#EEEEEE" "#777777")))
      (should (equal (mapcar (lambda (x) (at x 7)) '(91 92 99)) '("#BBBBBB" "#777777" "#777777"))))
    (cl-flet ((at (x y) (lispm-desktop-test--pixel inactive x y)))
      (should (equal (list (at 96 0) (at 99 3) (at 95 7)) '("#EEEEEE" "#BBBBBB" "#BBBBBB"))))))

(ert-deftest lispm-desktop-test-app-stickies-rolled-up-title-bar ()
  "A note rolled up has a taller title bar, edged at its bottom, its boxes
in the middle."
  (let ((svg (lispm-desktop-app-stickies-draw-title-bar '("#CCFFCC" "#66FF66" "#00EE00") 120 17 t)))
    (cl-flet ((at (x y) (lispm-desktop-test--pixel svg x y)))
      (should (equal (at 60 16) "#66FF66"))
      ;; The close box is rows 5 to 11: its top inner line on row 6.
      (should (equal (list (at 6 6) (at 6 4) (at 11 11)) '("#00EE00" "#66FF66" "#00EE00"))))))

(defun lispm-desktop-test--stickies-p ()
  "Return non-nil when a lispm-stickies the desktop shows notes of is on
the load path: one with a frontend's variables, of after 2026-10-25."
  (when-let* ((file (locate-library "lispm-stickies.el" t)))
    (with-temp-buffer
      (insert-file-contents file)
      (search-forward "lispm-stickies-show-note-function" nil t))))

(defvar lispm-stickies-file)
(defvar lispm-stickies--notes)
(defvar lispm-stickies--loaded)
(defvar lispm-stickies--quitting)
(defvar lispm-stickies-confirm-function)

(ert-deftest lispm-desktop-test-app-stickies-loaded ()
  "Once lispm-stickies is loaded, Stickies is one of the desktop's
applications, with its icon and the menus of Mac OS 9's Stickies, and
the desktop shows its notes: a note's buffer gets a title bar and a
bottom drawn for it, of its colour, and no scroll bar; throwing a note
away asks in an alert.  Unloaded, Stickies leaves the desktop's hooks
idle."
  (skip-unless (lispm-desktop-test--stickies-p))
  (let ((apps lispm-desktop-apps))
    (unwind-protect
        (progn
          (require 'lispm-stickies)
          (let ((props (alist-get 'stickies lispm-desktop-apps))
                (dir (make-temp-file "lispm-desktop-stickies" t)))
            (should (equal (plist-get props :name) "Stickies"))
            (should (file-readable-p (plist-get props :icon)))
            (should (eq (plist-get props :activate) #'lispm-desktop-app-stickies-open))
            (should (equal (mapcar #'cadr (funcall (plist-get props :menus)))
                           '("File" "Edit" "Note" "Color")))
            (should-not (funcall (plist-get props :running)))
            (should (eq lispm-stickies-show-note-function #'lispm-desktop-app-stickies--show))
            (should (eq lispm-stickies-confirm-function
                        (if (fboundp 'lispm-stickies-confirm)
                            #'lispm-stickies-confirm
                          #'lispm-desktop-app-stickies--confirm-legacy)))
            (dolist (confirm '(lispm-stickies-confirm ignore))
              (let ((lispm-stickies-confirm-function confirm))
                (lispm-desktop-app-stickies-setup)
                (should (eq lispm-stickies-confirm-function confirm))))
            ;; Loading an older Stickies retains the same alert without
            ;; overriding a custom hook or the newer Stickies default.
            (let* ((lispm-stickies-confirm-function 'lispm-stickies-yes-or-no-p)
                   (asked nil)
                   (answer 'cancel)
                   (lispm-ui-alert-function
                    (lambda (&rest args) (setq asked args) answer)))
              (lispm-desktop-app-stickies-setup)
              (should (eq lispm-stickies-confirm-function #'lispm-desktop-app-stickies--confirm-legacy))
              (should-not (funcall lispm-stickies-confirm-function "Throw this note away?"
                                  "Its text will be lost."))
              (should (equal asked '(caution "Throw this note away?"
                                     (("Cancel" cancel cancel) ("Throw Away" agree default))
                                     "Its text will be lost.")))
              (setq answer 'agree)
              (should (funcall lispm-stickies-confirm-function "Throw this note away?"
                               "Its text will be lost.")))
            (should (eq (keymap-lookup lispm-stickies-note-mode-map "C-c C-r") #'lispm-desktop-app-stickies-roll))
            (should (memq #'lispm-desktop-app-stickies--moved lispm-desktop-platinum-frame-moved-functions))
            (let ((lispm-stickies-file (expand-file-name "stickies.org" dir))
                  (lispm-stickies--notes nil)
                  (lispm-stickies--loaded nil))
              (unwind-protect
                  (cl-letf (((symbol-function 'lispm-desktop-app-stickies--open)
                             (lambda (buffer) (lispm-desktop-app-stickies--dress buffer) 'frame)))
                    (let ((note (lispm-stickies-new-note "Hello" 'blue)))
                      (with-current-buffer note
                        (should (equal tab-line-format '(:eval (lispm-desktop-app-stickies--title-bar))))
                        (should (equal mode-line-format '(:eval (lispm-desktop-app-stickies--bottom))))
                        (should (= left-fringe-width 1))
                        (should-not lispm-desktop-platinum-listed)
                        (should (equal (plist-get (cadr (assq 'tab-line face-remapping-alist)) :background)
                                       "#99FFFF"))
                        (lispm-stickies-set-color 'pink)
                        (should (equal (plist-get (cadr (assq 'tab-line face-remapping-alist)) :background)
                                       "#FFCCCC")))
                      (should (eq (lispm-desktop-app-stickies--scroll-bar note) 'no))
                      (should-not (lispm-desktop-app-stickies--scroll-bar (get-buffer-create " *other*")))
                      (let* ((asked nil)
                             (answer 'cancel)
                             (lispm-ui-alert-function
                              (lambda (&rest args) (push args asked) answer)))
                        (cl-letf (((symbol-function 'lispm-desktop-app-stickies--hide) #'ignore))
                          (lispm-stickies-close-note note))
                        (should (buffer-live-p note))
                        (should (equal (car asked)
                                       '(caution "Throw this note away?"
                                         (("Cancel" cancel cancel) ("Throw Away" agree default))
                                         "Its text will be lost.")))
                        (setq answer 'agree)
                        (cl-letf (((symbol-function 'lispm-desktop-app-stickies--hide) #'ignore))
                          (lispm-stickies-close-note note))
                        (should-not (buffer-live-p note)))))
                (let ((lispm-stickies--quitting t))
                  (mapc #'kill-buffer (seq-filter #'buffer-live-p lispm-stickies--notes)))
                (delete-directory dir t)))))
      (when (featurep 'lispm-stickies)
        (unload-feature 'lispm-stickies t))
      (should-not (lispm-desktop-app-stickies--scroll-bar (current-buffer)))
      (should-not (lispm-desktop-app-stickies--running-p))
      (setq lispm-desktop-apps apps))))

;;;; The chat applications

(ert-deftest lispm-desktop-test-app-chat-count ()
  "A conversation's count of messages unread: none without, bold while
unread, in red where they name you, as many as name you where that is
known, else as many as are unread."
  (should-not (lispm-desktop-app-chat--count '(:unread 0)))
  (should-not (lispm-desktop-app-chat--count '(:unread t :mentions 0)))
  (let ((count (lispm-desktop-app-chat--count '(:unread 3))))
    (should (equal count "3"))
    (should (eq (get-text-property 0 'face count) 'lispm-desktop-app-chat-unread)))
  (let ((count (lispm-desktop-app-chat--count '(:unread 3 :mentions 1))))
    (should (equal count "1"))
    (should (eq (get-text-property 0 'face count) 'lispm-desktop-app-chat-mentions)))
  (should (equal (lispm-desktop-app-chat--count '(:unread 2 :mentions t)) "2"))
  (should (equal (lispm-desktop-app-chat--count '(:unread t :mentions 4)) "4")))

(ert-deftest lispm-desktop-test-app-chat-line ()
  "A network's line holds its name in bold, and what it says of it; a
conversation's is indented under it, its name bold while it is unread."
  (let ((heading (lispm-desktop-app-chat-line '(:name "Libera.Chat" :heading t :state "connecting…")))
        (read (lispm-desktop-app-chat-line '(:name "#emacs" :unread 0)))
        (unread (lispm-desktop-app-chat-line '(:name "#lispm" :unread 2))))
    (should (equal (substring-no-properties heading) " Libera.Chat  connecting…"))
    (should (eq (get-text-property 1 'face heading) 'lispm-desktop-app-chat-heading))
    (should (equal (substring-no-properties read) "    #emacs"))
    (should-not (get-text-property 4 'face read))
    (should (string-prefix-p "    #lispm " (substring-no-properties unread)))
    (should (eq (get-text-property 4 'face unread) 'lispm-desktop-app-chat-unread))
    (should (string-suffix-p "2" (substring-no-properties unread)))))

(defvar lispm-desktop-test--conversations nil
  "The conversations of the list of `lispm-desktop-test-chat-list-mode'.")

(define-derived-mode lispm-desktop-test-chat-list-mode lispm-desktop-app-chat-list-mode "Test"
  "A list of conversations for the tests."
  (setq-local lispm-desktop-app-chat-conversations-function (lambda () lispm-desktop-test--conversations)))

(ert-deftest lispm-desktop-test-app-chat-refresh ()
  "The list is drawn again only where its conversations changed, point
staying on the conversation it was on; a buffer that is no list is left
alone."
  (let ((lispm-desktop-test--conversations
         '((:key net :name "Net" :heading t) (:key a :name "#a" :unread 0) (:key b :name "#b" :unread 1))))
    (with-temp-buffer
      (lispm-desktop-test-chat-list-mode)
      (lispm-desktop-app-chat-refresh)
      (should (equal (count-lines (point-min) (point-max)) 3))
      (forward-line 2)
      (should (eq (plist-get (lispm-desktop-app-chat-conversation) :key) 'b))
      (let ((tick (buffer-modified-tick)))
        (lispm-desktop-app-chat-refresh)
        (should (= tick (buffer-modified-tick))))
      (setq lispm-desktop-test--conversations
            (append (seq-take lispm-desktop-test--conversations 1)
                    '((:key c :name "#c" :unread 0))
                    (cdr lispm-desktop-test--conversations)))
      (lispm-desktop-app-chat-refresh)
      (should (equal (count-lines (point-min) (point-max)) 4))
      (should (eq (plist-get (lispm-desktop-app-chat-conversation) :key) 'b))
      (should (equal (lispm-desktop-app-chat-unread-status lispm-desktop-test--conversations) "1 unread"))))
  (with-temp-buffer
    (insert "not a list")
    (let ((lispm-desktop-app-chat-conversations-function (lambda () '((:key x :name "x")))))
      (lispm-desktop-app-chat-refresh t))
    (should (equal (buffer-string) "not a list"))))

(defcustom lispm-desktop-test-chat-option 'standard
  "An option of a chat application, for the tests."
  :type 'symbol
  :group 'lispm-desktop)

(ert-deftest lispm-desktop-test-app-chat-set-options ()
  "A chat application's option is set as its window wants it while it is
as the package ships it, never where you set it or customized it."
  (let ((options '((lispm-desktop-test-chat-option desktop shipped))))
    (unwind-protect
        (progn
          (dolist (value '(standard shipped))
            (set-default 'lispm-desktop-test-chat-option value)
            (lispm-desktop-app-chat-set-options options)
            (should (eq lispm-desktop-test-chat-option 'desktop)))
          (set-default 'lispm-desktop-test-chat-option 'yours)
          (lispm-desktop-app-chat-set-options options)
          (should (eq lispm-desktop-test-chat-option 'yours))
          (set-default 'lispm-desktop-test-chat-option 'standard)
          (put 'lispm-desktop-test-chat-option 'saved-value '('standard))
          (lispm-desktop-app-chat-set-options options)
          (should (eq lispm-desktop-test-chat-option 'standard)))
      (put 'lispm-desktop-test-chat-option 'saved-value nil)
      (set-default 'lispm-desktop-test-chat-option 'standard))))

(ert-deftest lispm-desktop-test-app-erc-channel-name ()
  "A channel's name typed gets its # unless it has a channel's prefix."
  (should (equal (lispm-desktop-app-erc-channel-name "emacs") "#emacs"))
  (should (equal (lispm-desktop-app-erc-channel-name " #emacs ") "#emacs"))
  (should (equal (lispm-desktop-app-erc-channel-name "##lispm") "##lispm"))
  (should (equal (lispm-desktop-app-erc-channel-name "&local") "&local"))
  (should-error (lispm-desktop-app-erc-channel-name "  ") :type 'user-error))

(ert-deftest lispm-desktop-test-app-erc-keeps-networks ()
  "A network connected to is kept, and its channels as they are joined and
left, whatever their case; connecting to it again keeps its channels."
  (let ((lispm-desktop-app-erc-networks nil)
        (saves 0))
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value) (cl-incf saves) (set variable value))))
      (lispm-desktop-app-erc--remember '(:server "irc.libera.chat" :port 6697 :tls t :nick "me"))
      (lispm-desktop-app-erc--keep-channel "IRC.libera.chat" "#emacs" t)
      (lispm-desktop-app-erc--keep-channel "irc.libera.chat" "#lispm" t)
      (should (= saves 3))
      (lispm-desktop-app-erc--keep-channel "irc.libera.chat" "#EMACS" t)
      (lispm-desktop-app-erc--keep-channel "irc.oftc.net" "#debian" t)
      (should (= saves 3))
      (lispm-desktop-app-erc--keep-channel "irc.libera.chat" "#Emacs" nil)
      (lispm-desktop-app-erc--remember '(:server "irc.libera.chat" :port 6697 :tls t :nick "me2"))
      (should (equal lispm-desktop-app-erc-networks
                     '((:server "irc.libera.chat" :port 6697 :tls t :nick "me2" :channels ("#lispm"))))))))

(ert-deftest lispm-desktop-test-app-erc-unread ()
  "A conversation's messages unread are as ERC tracks them, named where
the face ERC tracks them with is your nickname's."
  (require 'erc-track)
  (with-temp-buffer
    (let ((plain (current-buffer)))
      (with-temp-buffer
        (let ((named (current-buffer)))
          (dlet ((erc-modified-channels-alist `((,plain 4 . erc-default-face)
                                                (,named 2 erc-current-nick-face erc-default-face))))
            (should (equal (lispm-desktop-app-erc--unread plain) '(4 . nil)))
            (should (equal (lispm-desktop-app-erc--unread named) '(2 . t)))
            (with-temp-buffer
              (should (equal (lispm-desktop-app-erc--unread (current-buffer)) '(0 . nil))))))))))

(ert-deftest lispm-desktop-test-app-slack-keeps-secrets ()
  "A workspace's token and cookie are kept with auth-source, as
emacs-slack's manual keeps them, and read back; one kept already is left
as it is."
  (let* ((file (make-temp-file "lispm-desktop-test-authinfo"))
         (auth-sources (list file))
         (auth-source-save-behavior t)
         (workspace '(:name "lispm" :user "me@example.com"))
         (host (lispm-desktop-app-slack--host workspace)))
    (unwind-protect
        (progn
          (auth-source-forget-all-cached)
          (should (equal host "lispm.slack.com"))
          (should-not (lispm-desktop-app-slack--secret host "me@example.com"))
          (lispm-desktop-app-slack--keep-secret host "me@example.com" "xoxc-token")
          (lispm-desktop-app-slack--keep-secret host "me@example.com^cookie" "xoxd-cookie")
          (lispm-desktop-app-slack--keep-secret host "me@example.com" "xoxc-other")
          (should (equal (lispm-desktop-app-slack--secret host "me@example.com") "xoxc-token"))
          (should (equal (lispm-desktop-app-slack--secret host "me@example.com^cookie") "xoxd-cookie")))
      (auth-source-forget-all-cached)
      (delete-file file))))

(ert-deftest lispm-desktop-test-app-telega-missing ()
  "Telega's window says what it lacks first: TDLib, a TDLib new enough, a C
compiler, then telega-server built; nothing once it is built, or when
telega-server runs in Docker."
  (let* ((root (make-temp-file "lispm-desktop-test-telega" t))
         (prefix (expand-file-name "prefix" root))
         (version-file (expand-file-name "lib/cmake/Td/TdConfigVersion.cmake" prefix))
         (programs '("cc" "make")))
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find)
                   (lambda (name &optional _remote)
                     (cond ((member name programs) (concat "/usr/bin/" name))
                           ((string-match-p "telega-server" name)
                            (let ((file (expand-file-name name (expand-file-name "telega" root))))
                              (and (file-exists-p file) file)))))))
          (dlet ((telega-use-docker nil)
                 (telega-directory (expand-file-name "telega" root))
                 (telega-server-command "telega-server")
                 (telega-server-libs-prefix (expand-file-name "nowhere" root))
                 (telega-tdlib-min-version "1.8.66")
                 (lispm-desktop-app-telega-tdlib-prefixes (list prefix)))
            (should (eq (lispm-desktop-app-telega-missing) 'tdlib))
            (should (string-search lispm-desktop-app-telega-tdlib-command (lispm-desktop-app-telega--page-text)))
            (should (equal (car (car (lispm-desktop-app-telega--page-buttons))) "Copy Command"))
            ;; As the catalog declares TDLib, the Installer installs it.
            (cl-letf (((symbol-function 'lispm-desktop-app-ui-needs)
                       (lambda (_app) '((library "TDLib" :for "Telegram" :brew "tdlib" :head t
                                                 :file "include/td/telegram/td_json_client.h")
                                        (program "cc" :for "building telega-server" :xcode t))))
                      ((symbol-function 'lispm-desktop-needs--brew-prefix) (lambda () root)))
              (should (equal (lispm-desktop-app-telega--page-buttons)
                             '(("Install TDLib…" lispm-desktop-app-telega-install)
                               ("Check Again" lispm-desktop-app-telega-check-again)))))
            (make-directory (expand-file-name "include/td/telegram" prefix) t)
            (write-region "" nil (expand-file-name "include/td/telegram/td_json_client.h" prefix))
            (make-directory (file-name-directory version-file) t)
            (write-region "set(PACKAGE_VERSION \"1.8.0\")\n" nil version-file)
            (should (equal (lispm-desktop-app-telega-tdlib-version prefix) "1.8.0"))
            (should (eq (lispm-desktop-app-telega-missing) 'old-tdlib))
            (write-region "set(PACKAGE_VERSION \"1.8.70\")\n" nil version-file)
            (setq programs nil)
            (should (eq (lispm-desktop-app-telega-missing) 'compiler))
            (setq programs '("cc" "make"))
            (should (eq (lispm-desktop-app-telega-missing) 'server))
            (should (equal (lispm-desktop-app-telega--page-buttons)
                           '(("Build telega-server" lispm-desktop-app-telega-build))))
            (make-directory telega-directory t)
            (write-region "" nil (expand-file-name "telega-server" telega-directory))
            (should-not (lispm-desktop-app-telega-missing))
            (delete-file (expand-file-name "telega-server" telega-directory))
            (setq telega-use-docker t)
            (should-not (lispm-desktop-app-telega-missing))))
      (delete-directory root t))))

(ert-deftest lispm-desktop-test-app-ui-every-application-described ()
  "Every application of the App Store's catalog is described where what is
found out of it is not enough, each board's functions defined."
  (dolist (key '(tetris-mode snake-mode pong 5x5-mode gomoku-mode solitaire-mode blackbox-mode
                 mpuz-mode bubbles-mode life-mode hanoi dun-mode doctor-mode calc-mode calendar-mode
                 elfeed-search-mode emms-browser-mode erc-mode slack-mode slack-buffer-mode
                 telega-root-mode telega-chat-mode lispm-desktop-app-erc-list-mode
                 lispm-desktop-app-slack-list-mode lispm-desktop-app-telega-setup-mode lispm-rotom-mode
                 lispm-1password-mode lispm-1password-item-mode lispm-security-mode
                 lispm-security-finding-mode lispm-mycin-mode lispm-shrdlu-mode lispm-shrdlu-world-mode
                 lispm-comfyui-mode lispm-comfyui-workflows-mode))
    (let ((skin (alist-get key lispm-desktop-app-ui-skins)))
      (should skin)
      (when-let* ((board (plist-get skin :board)))
        (dolist (property '(:cells :tiles :cursor :click :draw :model))
          (let ((function (plist-get board property)))
            (when (and function (symbolp function))
              (should (fboundp function)))))))))

(provide 'lispm-desktop-test-stickies-and-chat)
;;; lispm-desktop-test-stickies-and-chat.el ends here
