;;; lispm-desktop-test-interface-and-yeetube.el --- Interface and yeetube tests  -*- lexical-binding: t; -*-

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

;;;; Applications' interface

(defun lispm-desktop-test-app-start-game () "Start." (interactive))
(defun lispm-desktop-test-app-pause-game () "Pause." (interactive))
(defun lispm-desktop-test-app-undo () "Undo." (interactive))
(defun lispm-desktop-test-app-left () "Left." (interactive))
(defun lispm-desktop-test-app-click () "Click." (interactive))
(defvar lispm-desktop-test-app-score 1234)

(defvar-keymap lispm-desktop-test-app-mode-map
  "n" #'lispm-desktop-test-app-start-game
  "p" #'lispm-desktop-test-app-pause-game
  "u" #'lispm-desktop-test-app-undo
  "<left>" #'lispm-desktop-test-app-left
  "<mouse-1>" #'lispm-desktop-test-app-click
  "?" #'describe-mode)

(define-derived-mode lispm-desktop-test-app-mode special-mode "Test App"
  "A game's mode, for the applications' interface's tests.")

(define-derived-mode lispm-desktop-test-app-derived-mode lispm-desktop-test-app-mode "Derived"
  "A mode derived from the test game's.")

(ert-deftest lispm-desktop-test-app-ui-finds-commands ()
  "An application's own commands are found in its keymap, with the keys
typing them; Emacs's own of its parent keymap and those of the mouse
alone are not."
  (with-temp-buffer
    (lispm-desktop-test-app-mode)
    (let ((commands (lispm-desktop-app-ui-commands)))
      (should (seq-set-equal-p (mapcar #'car commands)
                               '(lispm-desktop-test-app-start-game lispm-desktop-test-app-pause-game
                                 lispm-desktop-test-app-undo lispm-desktop-test-app-left)))
      (should (equal (cdr (assq 'lispm-desktop-test-app-start-game commands)) (list [?n])))
      (should (equal (cdr (assq 'lispm-desktop-test-app-left commands)) '([left]))))))

(ert-deftest lispm-desktop-test-app-ui-labels ()
  "Commands are named as a menu names them: the application's prefix off,
words capitalized but the small ones, acronyms in capitals."
  (with-temp-buffer
    (lispm-desktop-test-app-mode)
    (should (equal (lispm-desktop-app-ui-command-label 'lispm-desktop-test-app-start-game) "Start Game")))
  (should (equal (lispm-desktop-app-ui-label "browse-url") "Browse URL"))
  (should (equal (lispm-desktop-app-ui-label "move-to-the-left") "Move to the Left"))
  (should (equal (lispm-desktop-app-ui-label "5x5-new") "5x5 New")))

(ert-deftest lispm-desktop-test-app-ui-found-buttons-and-status ()
  "Without a skin, an application gets buttons for its commands starting,
pausing and undoing, and its score on its status, found by their names."
  (let ((lispm-desktop-app-ui-skins nil))
    (with-temp-buffer
      (lispm-desktop-test-app-mode)
      (should (equal (lispm-desktop-app-ui-buttons)
                     '(("New Game" lispm-desktop-test-app-start-game t)
                       ("Pause" lispm-desktop-test-app-pause-game t)
                       ("Undo" lispm-desktop-test-app-undo t))))
      (should (equal (lispm-desktop-app-ui-status) '("Score 1,234"))))
    (with-temp-buffer
      (let ((map (make-sparse-keymap)))
        (defalias 'lispm-desktop-test-app-new (lambda () (interactive)))
        (unwind-protect
            (progn
              (keymap-set map "N" #'lispm-desktop-test-app-new)
              (lispm-desktop-test-app-mode)
              (use-local-map map)
              (should (equal (lispm-desktop-app-ui-buttons)
                             '(("New" lispm-desktop-test-app-new t))))
              (should (eq (lispm-desktop-app-ui--new-command) #'lispm-desktop-test-app-new)))
          (fmakunbound 'lispm-desktop-test-app-new))))))

(ert-deftest lispm-desktop-test-app-ui-skins ()
  "A skin says what is not found out; a mode derived from its mode takes it,
labels and status are read as the window is drawn, and one failing, as
before its game is set up, says nothing rather than signalling."
  (let ((lispm-desktop-app-ui-skins nil)
        (paused nil))
    (lispm-desktop-app-ui-define 'lispm-desktop-test-app-mode
      :status (lambda () (list "Fine" nil ""))
      :buttons `((,(lambda () (if paused "Resume" "Pause")) ignore ,(lambda () paused))
                 (,(lambda () (error "Not yet")) ignore)))
    (with-temp-buffer
      (lispm-desktop-test-app-derived-mode)
      (should (equal (lispm-desktop-app-ui-status) '("Fine")))
      (should (equal (lispm-desktop-app-ui-buttons) '(("Pause" ignore nil) ("…" ignore t))))
      (setq paused t)
      (should (equal (car (lispm-desktop-app-ui-buttons)) '("Resume" ignore t))))
    (lispm-desktop-app-ui-define 'lispm-desktop-test-app-mode :status (lambda () (error "Not yet")))
    (with-temp-buffer
      (lispm-desktop-test-app-mode)
      (should-not (lispm-desktop-app-ui-status)))))

(ert-deftest lispm-desktop-test-app-ui-declared-commands ()
  "A mode declaring its commands with lispm-kit, plain data on its symbol
read without lispm-kit, gets its main commands as buttons and its keys
in its keys window, its own before those of the mode it derives from; a
skin's :buttons and :keys still win."
  (let ((lispm-desktop-app-ui-skins nil)
        (paused nil))
    (unwind-protect
        (progn
          (put 'lispm-desktop-test-app-mode 'lispm-kit-commands
               '((:command lispm-desktop-test-app-start-game :key ("n") :help "Start a game"
                  :label "New Game" :button "New")
                 (:command lispm-desktop-test-app-undo :key ("u") :label "Undo")
                 (:command lispm-desktop-test-app-click :label "Click")))
          (put 'lispm-desktop-test-app-derived-mode 'lispm-kit-commands
               `((:command lispm-desktop-test-app-pause-game :key ("p") :help "Pause or resume"
                  :button ,(lambda () (if paused "Resume" "Pause")) :enabled ,(lambda () paused))
                 (:command lispm-desktop-test-app-undo :key ("u") :help "Take back a move")))
          (with-temp-buffer
            (lispm-desktop-test-app-derived-mode)
            (should (equal (lispm-desktop-app-ui-buttons)
                           '(("Pause" lispm-desktop-test-app-pause-game nil)
                             ("New" lispm-desktop-test-app-start-game t))))
            (setq paused t)
            (should (equal (car (lispm-desktop-app-ui-buttons)) '("Resume" lispm-desktop-test-app-pause-game t)))
            ;; Undo once, as the derived mode says it; Click has no key.
            (should (equal (lispm-desktop-app-ui-key-list)
                           '(("p" . "Pause or resume") ("u" . "Take back a move") ("n" . "Start a game")))))
          (with-temp-buffer
            (lispm-desktop-test-app-mode)
            (should (equal (lispm-desktop-app-ui-key-list) '(("n" . "Start a game") ("u" . "Undo")))))
          (lispm-desktop-app-ui-define 'lispm-desktop-test-app-mode :buttons '(("Go" ignore)) :keys '(("x" . "Ex")))
          (with-temp-buffer
            (lispm-desktop-test-app-derived-mode)
            (should (equal (lispm-desktop-app-ui-buttons) '(("Go" ignore t))))
            (should (equal (lispm-desktop-app-ui-key-list) '(("x" . "Ex"))))))
      (put 'lispm-desktop-test-app-mode 'lispm-kit-commands nil)
      (put 'lispm-desktop-test-app-derived-mode 'lispm-kit-commands nil))))

(ert-deftest lispm-desktop-test-app-ui-skin-of-an-application ()
  "An application whose buffer has no mode of its own is described by its
key, and :run, said by a skin naming it with :app, opens it."
  (let ((lispm-desktop-app-ui-skins nil)
        (lispm-desktop-app-ui--buffers nil)
        (ran nil))
    (lispm-desktop-app-ui-define 'pong :title "Pong!")
    (lispm-desktop-app-ui-define 'lispm-desktop-test-app-mode :app 'test :run (lambda () (setq ran 'run)))
    (with-temp-buffer
      (setq lispm-desktop-app-ui--app 'pong)
      (should (equal (lispm-desktop-app-ui-get :title) "Pong!")))
    (lispm-desktop-app-ui-run 'test 'ignore)
    (should (eq ran 'run))
    (setq ran nil)
    (lispm-desktop-app-ui-run 'other (lambda () (interactive) (setq ran 'command)))
    (should (eq ran 'command))))

(with-eval-after-load 'lispm-ui-form
  (define-derived-mode lispm-desktop-test-form-mode lispm-ui-form-mode "Pet Settings"
    "A form of an application's own mode, for `lispm-desktop-test-app-ui-title'."))

(ert-deftest lispm-desktop-test-app-ui-title ()
  "A skin's title is a string, translated, or a function returning one,
called in the window's buffer, as LispM's forms and the Characters
application give theirs; with neither, the window has the application's
name."
  (let ((lispm-desktop-app-ui-skins nil))
    (lispm-desktop-app-ui-define 'lispm-desktop-test-app-mode :title "Pong!")
    (with-temp-buffer
      (lispm-desktop-test-app-mode)
      (lispm-desktop-app-ui-mode)
      (should (equal (lispm-desktop-platinum-title-text) "Pong!")))
    (lispm-desktop-app-ui-define 'lispm-desktop-test-app-mode :title (lambda () (buffer-name)))
    (with-temp-buffer
      (lispm-desktop-test-app-mode)
      (lispm-desktop-app-ui-mode)
      (should (equal (lispm-desktop-platinum-title-text) (buffer-name))))
    (when (require 'lispm-ui-form nil t)
      (let ((lispm-ui-form-glyph-function nil)
            (lispm-ui-form-choose-function #'lispm-ui-form-choose)
            (lispm-ui-form-drawn-hook nil)
            (enable-theme-functions nil)
            (lispm-desktop-language-changed-hook nil))
        (lispm-desktop-form-setup)
        (let ((buffer (lispm-ui-form "Pet" '((name :type text :label "Name")))))
          (unwind-protect
              (with-current-buffer buffer
                (lispm-desktop-app-ui-mode)
                (should (equal (lispm-desktop-platinum-title-text) "Pet")))
            (kill-buffer buffer)))
        ;; An application's form in a mode of its own, as Mail's settings
        ;; are, is titled as any form is.
        (when (memq 'rows lispm-ui-form-types)
          (let ((buffer (lispm-ui-form "Pet Settings" '((name :type text :label "Name"))
                                       :mode #'lispm-desktop-test-form-mode)))
            (unwind-protect
                (with-current-buffer buffer
                  (lispm-desktop-app-ui-mode)
                  (should (equal (lispm-desktop-platinum-title-text) "Pet Settings")))
              (kill-buffer buffer))))))))

(ert-deftest lispm-desktop-test-app-ui-reopens-on-its-buffer ()
  "An application opened again shows the buffer its window showed when it
closed, as a game is found where it was left; once that buffer is gone,
its command runs again."
  (let ((lispm-desktop-app-ui-skins nil)
        (ran nil))
    (with-temp-buffer
      (let ((lispm-desktop-app-ui--buffers (list (cons 'test (current-buffer)))))
        (save-window-excursion
          (lispm-desktop-app-ui-run 'test (lambda () (interactive) (setq ran t)))
          (should (eq (window-buffer) (current-buffer))))
        (should-not ran)))
    (let ((lispm-desktop-app-ui--buffers (list (cons 'test (generate-new-buffer "gone")))))
      (kill-buffer (cdar lispm-desktop-app-ui--buffers))
      (lispm-desktop-app-ui-run 'test (lambda () (interactive) (setq ran t)))
      (should ran))))

(ert-deftest lispm-desktop-test-app-ui-restores-its-panes ()
  "An application whose window holds several panes is opened again by its
:restore, :run or command, which lays them out, rather than on the buffer
it showed; its :size is the size its window first opens at, and a pane
with :bottom nil still keeps its bottom when the look puts window
controls on bottom placards."
  (let ((lispm-desktop-app-ui-skins nil)
        (lispm-desktop-app-ui--panes nil)
        (restored nil)
        (ran-command nil))
    (lispm-desktop-app-ui-define 'lispm-desktop-test-app-mode :app 'test :size '(1000 . 600)
                                 :bottom nil
                                 :restore (lambda () (setq restored t)))
    (with-temp-buffer
      (lispm-desktop-test-app-mode)
      (let ((lispm-desktop-look 'platinum))
        (should-not (lispm-desktop-app-ui--bottom-p)))
      (let ((lispm-desktop-look 'genera))
        (should (lispm-desktop-app-ui--bottom-p)))
      (let ((lispm-desktop-app-ui--buffers (list (cons 'test (current-buffer)))))
        (save-window-excursion
          (lispm-desktop-app-ui-run 'test 'ignore))
        (should restored))
      (let ((lispm-desktop-app-ui--buffers (list (cons 'multi (current-buffer))))
            (lispm-desktop-app-ui--panes '(multi)))
        (save-window-excursion
          (lispm-desktop-app-ui-run 'multi (lambda () (interactive) (setq ran-command t))))
        (should ran-command)))
    (should (equal (lispm-desktop-app-ui-window-size 'test) '(1000 . 600)))
    (should-not (lispm-desktop-app-ui-window-size 'other))))

(ert-deftest lispm-desktop-test-mail-application ()
  "The Mail menu reads, writes and checks mail with the installed
application reading it, Emacs's `read-mail-command', in its window."
  (let ((lispm-desktop-store-installed '((notes :kind app :command notes)
                                         (mail :kind app :command lispm-desktop-test-read-mail)))
        (read-mail-command 'lispm-desktop-test-read-mail)
        (lispm-desktop-platinum-open-mail-functions (list #'lispm-desktop-store--open-mail))
        (lispm-desktop-platinum-check-mail-functions nil)
        (opened nil)
        (checked nil))
    (should (eq (lispm-desktop-store-mail-application) 'mail))
    (cl-letf (((symbol-function 'lispm-desktop-store-open) (lambda (app) (push app opened)))
              ((symbol-function 'display-time-update) #'ignore))
      (lispm-desktop-platinum-read-mail)
      (should (equal opened '(mail)))
      (add-hook 'lispm-desktop-platinum-check-mail-functions (lambda () (setq checked t)))
      (lispm-desktop-platinum-check-mail)
      (should checked)))
  (let ((lispm-desktop-store-installed nil)
        (read-mail-command 'rmail))
    (should-not (lispm-desktop-store-mail-application))))

(ert-deftest lispm-desktop-test-app-ui-keys-window ()
  "An application's keys window lists each key cap and what it does, and
has no bottom saying where point is in the list."
  (with-temp-buffer
    (lispm-desktop-app-ui-keys-mode)
    (should-not mode-line-format)
    (let ((inhibit-read-only t))
      (lispm-desktop-app-ui--insert-keys '(("p" . "Pause or resume") ("←  →" . "Move"))))
    (should (string-search "Pause or resume" (buffer-string)))
    (should (= (count-lines (point-min) (point-max)) 3))))

(ert-deftest lispm-desktop-test-app-ui-questions-in-alerts ()
  "A question asked in an application's window is asked in an alert,
without its (y or n); asked elsewhere, as Emacs asks it."
  (let ((asked nil))
    (cl-letf (((symbol-function 'lispm-ui-popup-available-p) #'always)
              ((symbol-function 'lispm-ui-alert)
               (lambda (icon message buttons &optional _detail)
                 (setq asked (list icon message (mapcar #'car buttons)))
                 t)))
      (should (eq (lispm-desktop-app-ui--asking (lambda (&rest _) 'emacs) "Start a new game? (y or n) ")
                  'emacs))
      (should-not asked)
      (cl-letf (((symbol-function 'lispm-desktop-app-ui-app) (lambda (&optional _) 'test)))
        (should (lispm-desktop-app-ui--asking #'ignore "Start a new game? (y or n) "))))
    (should (equal asked '(caution "Start a new game?" ("Yes" "No"))))))

(ert-deftest lispm-desktop-test-app-ui-letters-for-arrows ()
  "Where an application binds the arrows and not C-b, C-f, C-p, C-n, the
letters do what its arrows do, as an HHKB has no arrows."
  (with-temp-buffer
    (lispm-desktop-test-app-mode)
    (let ((map (lispm-desktop-app-ui--letters-map)))
      (should (eq (keymap-lookup map "C-b") 'lispm-desktop-test-app-left))
      (should-not (keymap-lookup map "C-f")))))

(ert-deftest lispm-desktop-test-app-ui-menus ()
  "An application's menus are File, its own, here one of its commands under
Game, a game's, and Help; their items run in its window, showing the keys
typing them there."
  (let ((lispm-desktop-app-ui-skins nil)
        (lispm-desktop-apps (list (list 'test :name "Test" :category 'games)))
        (ran nil))
    (save-window-excursion
      (with-temp-buffer
        (lispm-desktop-test-app-mode)
        (switch-to-buffer (current-buffer))
        (let ((window (selected-window)))
          (cl-letf (((symbol-function 'lispm-desktop-app-ui-window) (lambda (_) window))
                    ((symbol-function 'lispm-desktop-test-app-start-game)
                     (lambda () (interactive) (setq ran (current-buffer)))))
            (let* ((menus (lispm-desktop-app-ui-menus 'test))
                   (game (funcall (nth 2 (nth 1 menus))))
                   (file (funcall (nth 2 (nth 0 menus)))))
              (should (equal (mapcar #'cadr menus) '("File" "Game" "Help")))
              (should (equal (plist-get (car game) :label) "Start Game"))
              (should (equal (plist-get (car game) :key) "n"))
              (should (equal (plist-get (car file) :label) "New Game"))
              (with-temp-buffer
                (funcall (plist-get (car game) :action)))
              (should (eq ran (window-buffer window))))))))))

(ert-deftest lispm-desktop-test-app-ui-store-applications ()
  "An application the App Store installs gets the interface's menus, its
category and its description, from which the interface tells a game."
  (let ((lispm-desktop-apps nil))
    (lispm-desktop-store--register-app
     'calc '(:kind app :name "Calculator" :command calc :category utilities :description "Calc."))
    (let ((app (alist-get 'calc lispm-desktop-apps)))
      (should (eq (plist-get app :category) 'utilities))
      (should (equal (plist-get app :description) "Calc."))
      (should (equal (mapcar #'cadr (funcall (plist-get app :menus))) '("File" "Help"))))
    (should-not (lispm-desktop-app-ui-game-p 'calc))))

(ert-deftest lispm-desktop-test-store-application-opens-closed ()
  "An application the App Store opens by its command can be opened while
its window is closed, and is not running then, nor in the Application
menu."
  (let ((lispm-desktop-apps (list (assq 'desktop lispm-desktop-apps))))
    (lispm-desktop-store--register-app 'calc '(:kind app :name "Calculator" :command calc))
    (cl-letf (((symbol-function 'lispm-desktop-app-window-open-p) #'ignore))
      (should (lispm-desktop-apps-openable-p 'calc))
      (should-not (lispm-desktop-apps-running-p 'calc))
      (should-not (assq 'calc (lispm-desktop-apps--available))))
    (cl-letf (((symbol-function 'lispm-desktop-app-window-open-p) (lambda (id) (eq id 'calc))))
      (should (lispm-desktop-apps-running-p 'calc)))))

(ert-deftest lispm-desktop-test-app-ui-own-menu-in-its-window ()
  "A skin's own menu lists its items as they stand in the application's
window, whichever buffer is current as the menu drops."
  (let ((lispm-desktop-app-ui-skins nil)
        (lispm-desktop-apps (list (list 'test :name "Test"))))
    (lispm-desktop-app-ui-define 'lispm-desktop-test-app-mode
      :menu (cons "Thing" (lambda () (list (list :label (buffer-name) :action #'ignore)))))
    (save-window-excursion
      (with-temp-buffer
        (lispm-desktop-test-app-mode)
        (switch-to-buffer (current-buffer))
        (let* ((name (buffer-name))
               (menu (car (lispm-desktop-app-ui--mode-menus 'test (selected-window)))))
          (should (equal (nth 1 menu) "Thing"))
          (with-temp-buffer
            (should (equal (plist-get (car (funcall (nth 2 menu))) :label) name))))))))

;;;; Yeetube

(defvar yeetube-items)
(defvar yeetube--buffer-name)

(ert-deftest lispm-desktop-test-app-yeetube-described ()
  "Yeetube opens on its own command, titled by its name, without a strip
of buttons, YouTube's masthead taking the header line, and every function
its skin names is one."
  (let ((skin (alist-get 'yeetube-mode lispm-desktop-app-ui-skins)))
    (should (eq (plist-get skin :app) 'yeetube))
    (should (equal (plist-get skin :title) "Yeetube"))
    (should (eq (plist-get (lispm-desktop-app-ui--app-skin 'yeetube) :run) #'lispm-desktop-app-yeetube))
    (should (plist-member skin :buttons))
    (should-not (plist-get skin :buttons))
    (should (fboundp (plist-get skin :setup)))
    (should (fboundp (cdr (plist-get skin :menu))))
    (pcase-dolist (`(,function ,question ,button ,style) lispm-desktop-app-yeetube-questions)
      (should (symbolp function))
      (should (string-suffix-p ":" question))
      (should (stringp button))
      (should (memq style '(nil search))))))

(ert-deftest lispm-desktop-test-app-yeetube-page-words ()
  "Titles are broken as YouTube breaks them: at spaces, else between
characters, at most so many lines, the last cut with an ellipsis; counts
are written short, and the line under a title says views and age."
  (let ((measure (lambda (text) (* 10 (length text)))))
    (should (equal (lispm-desktop-app-yeetube-page-wrap "one two three" 80 2 measure) '("one two" "three")))
    (should (equal (lispm-desktop-app-yeetube-page-wrap "one two three four five" 80 2 measure)
                   '("one two" "three f…")))
    (should (equal (lispm-desktop-app-yeetube-page-wrap "abcdefghij" 40 2 measure) '("abcd" "efg…")))
    (should (equal (lispm-desktop-app-yeetube-page-wrap "" 40 2 measure) nil)))
  (should (equal (lispm-desktop-app-yeetube-page-views "96,521 views") "96K views"))
  (should (equal (lispm-desktop-app-yeetube-page-views "1,234 views") "1.2K views"))
  (should (equal (lispm-desktop-app-yeetube-page-views "1,234,567 views") "1.2M views"))
  (should (equal (lispm-desktop-app-yeetube-page-views "950 views") "950 views"))
  (should (equal (lispm-desktop-app-yeetube-page-views "No views") "No views"))
  (should (equal (lispm-desktop-app-yeetube-page-meta '(:views "96,521 views" :date "5 years ago" :type video))
                 "96K views • 5 years ago"))
  (should (equal (lispm-desktop-app-yeetube-page-meta '(:type playlist)) "Playlist")))

(ert-deftest lispm-desktop-test-app-yeetube-page-colours ()
  "The page takes YouTube's dark theme under a dark desktop theme, else its
light theme."
  (cl-letf (((symbol-function 'lispm-ui-color) (lambda (_) "#1e1e1e")))
    (should (eq (lispm-desktop-app-yeetube-page-colors) lispm-desktop-app-yeetube-page-dark)))
  (cl-letf (((symbol-function 'lispm-ui-color) (lambda (_) "#ffffff")))
    (should (eq (lispm-desktop-app-yeetube-page-colors) lispm-desktop-app-yeetube-page-light))))

(ert-deftest lispm-desktop-test-app-yeetube-page-drawings ()
  "A result is drawn as wide as asked, its title and channel written; the
masthead has its search box and button in its width, and the back arrow
while a video plays."
  (cl-letf (((symbol-function 'lispm-desktop-app-yeetube-page-thumbnail) #'ignore))
    (let ((svg (lispm-desktop-app-yeetube-page-result
                '(:id "a1" :title "Learn Emacs Lisp" :views "31,014 views" :date "2y ago"
                  :channel "Gavin" :duration "30:22" :type video)
                800 t)))
      (should (= (dom-attr svg 'width) 800))
      (should (string-search "Learn Emacs Lisp" (dom-texts svg)))
      (should (string-search "31K views" (dom-texts svg)))
      (should (string-search "30:22" (dom-texts svg)))))
  (let ((layout (lispm-desktop-app-yeetube-page-masthead-layout 860 nil)))
    (should-not (assq 'back layout))
    (pcase-let ((`(,x ,_ ,w ,_) (alist-get 'input layout))
                (`(,bx ,_ ,bw ,_) (alist-get 'button layout)))
      (should (= bx (+ x w)))
      (should (<= (+ bx bw) 860))))
  (should (assq 'back (lispm-desktop-app-yeetube-page-masthead-layout 860 t))))

(ert-deftest lispm-desktop-test-app-yeetube-player ()
  "YouTube's player plays inside a page of its own, served on this machine
for an id alone, as YouTube wants to know the page it is in; it is 16 by
9, leaving room under it."
  (let ((page (lispm-desktop-app-yeetube-page-player-html '(:id "a1_B-2" :type video))))
    (should (string-search "https://www.youtube.com/embed/a1_B-2?" page))
    (should (string-search "referrerpolicy=\"strict-origin-when-cross-origin\"" page)))
  (should (string-search "videoseries?list=PL1"
                         (lispm-desktop-app-yeetube-page-embed-url '(:id "PL1" :type playlist))))
  (pcase-let ((`(,status ,body ,type) (lispm-desktop-app-yeetube-serve "GET" "/watch/a1_B-2" nil "")))
    (should (equal status "200 OK"))
    (should (string-prefix-p "text/html" type))
    (should (string-search "embed/a1_B-2" body)))
  (should (string-search "videoseries?list=PL1"
                         (nth 1 (lispm-desktop-app-yeetube-serve "GET" "/playlist/PL1" nil ""))))
  (dolist (path '("/watch/<script>" "/watch/a1/../x" "/other/a1" "/watch/"))
    (should (equal (lispm-desktop-app-yeetube-serve "GET" path nil "") '("404 Not Found"))))
  (should (equal (lispm-desktop-app-yeetube-serve "POST" "/watch/a1" nil "") '("404 Not Found")))
  (should (equal (lispm-desktop-app-yeetube-page-player-size 832 1000) '(800 . 450)))
  (pcase-let ((`(,w . ,h) (lispm-desktop-app-yeetube-page-player-size 832 300)))
    (should (= h 198))
    (should (= w (round (/ 198 0.5625))))))

(ert-deftest lispm-desktop-test-app-yeetube-addresses ()
  "Yeetube's addresses are read for what they search and how they sort,
and every way Yeetube plays a video plays it on the watch page, the
video or playlist the address names."
  (should (equal (lispm-desktop-app-yeetube-words "https://youtube.com/search?q=emacs%20org%20mode&sp=CAISAhAB")
                 "emacs org mode"))
  (should (equal (lispm-desktop-app-yeetube-words
                  (concat "https://youtube.com/search?q=" (url-hexify-string "λ calculus")))
                 "λ calculus"))
  (should (equal (lispm-desktop-app-yeetube-words "https://youtube.com/@SystemCrafters/search?query=org") "org"))
  (should-not (lispm-desktop-app-yeetube-words "https://youtube.com/@SystemCrafters/videos"))
  (should-not (lispm-desktop-app-yeetube-words nil))
  (dlet ((yeetube-filter-code-alist '(("Relevance" . "EgIQAQ%253D%253D") ("Date" . "CAISAhAB"))))
    (should (equal (lispm-desktop-app-yeetube-filter "https://youtube.com/search?q=x&sp=CAISAhAB") "Date"))
    (should (equal (lispm-desktop-app-yeetube-filter "https://youtube.com/search?q=x&sp=EgIQAQ%253D%253D")
                   "Relevance")))
  (let ((watched nil) (mpv nil))
    (with-temp-buffer
      (let ((yeetube--buffer-name (buffer-name)))
        (cl-letf (((symbol-function 'lispm-desktop-app-yeetube-watch) (lambda (item) (push item watched)))
                  ((symbol-function 'yeetube--find-item) #'ignore)
                  ((symbol-function 'yeetube-mpv-play) (lambda (url &optional _) (push url mpv))))
          (lispm-desktop-app-yeetube-watch-url "https://youtube.com/watch?v=a1" "One")
          (lispm-desktop-app-yeetube-watch-url "https://youtube.com/playlist?list=PL1")
          (lispm-desktop-app-yeetube-watch-url "https://youtube.com/playlist?list=nil"))))
    (should (equal (reverse watched) '((:id "a1" :title "One" :type video) (:id "PL1" :title "" :type playlist))))
    (should (equal mpv '("https://youtube.com/playlist?list=nil")))))

(ert-deftest lispm-desktop-test-app-yeetube-window-keys ()
  "In Yeetube's window, s and / search in the masthead's box, a second
search while a question is open gives its field the keyboard rather than
asking again, Return does what the row is for, q and Delete leave the
watch page only, and a click on a row does what its button there is for."
  (let ((map lispm-desktop-app-yeetube-window-mode-map)
        (searched nil))
    (should (eq (keymap-lookup map "<remap> <yeetube-search>") #'lispm-desktop-app-yeetube-search))
    (should (eq (keymap-lookup map "/") #'lispm-desktop-app-yeetube-search))
    (should (eq (keymap-lookup map "RET") #'lispm-desktop-app-yeetube-activate))
    (should (eq (keymap-lookup lispm-desktop-app-yeetube-row-map "<mouse-1>") #'lispm-desktop-app-yeetube-click))
    (with-temp-buffer
      (should-not (keymap-lookup map "q"))
      (setq-local lispm-desktop-app-yeetube--view 'watch)
      (should (eq (keymap-lookup map "q") #'lispm-desktop-app-yeetube-back)))
    (save-window-excursion
      (delete-other-windows)
      (let ((field (split-window)))
        (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () field))
                  ((symbol-function 'yeetube-search) (lambda (_) (interactive (list "x")) (setq searched t))))
          (lispm-desktop-app-yeetube-search)
          (should (eq (selected-window) field))
          (should-not searched)))))
  (let ((hits '((share 790 52 70 36) (save 700 52 80 36))))
    (should (eq (lispm-desktop-app-yeetube--hit hits 800 60) 'share))
    (should (eq (lispm-desktop-app-yeetube--hit hits 701 87) 'save))
    (should-not (lispm-desktop-app-yeetube--hit hits 10 10))))

(ert-deftest lispm-desktop-test-app-yeetube-asks-plainly-elsewhere ()
  "A question Yeetube asks outside its window is asked as it would be, the
asking function's value returned."
  (should (equal (lispm-desktop-app-yeetube-ask "Search YouTube for:" "Search" (lambda () "emacs") 'search)
                 "emacs")))

(ert-deftest lispm-desktop-test-app-yeetube-results-in-their-window ()
  "Results coming once another window is selected are shown in the window
already showing Yeetube's list, point on the first of them."
  (let ((yeetube--buffer-name " *lispm-desktop-test-yeetube*")
        (shown-in nil))
    (save-window-excursion
      (delete-other-windows)
      (let* ((list-window (selected-window))
             (other (split-window))
             (buffer (get-buffer-create yeetube--buffer-name)))
        (unwind-protect
            (progn
              (set-window-buffer list-window buffer)
              (select-window other)
              (lispm-desktop-app-yeetube--render-in-place
               (lambda (title)
                 (setq shown-in (selected-window))
                 (with-current-buffer buffer
                   (let ((inhibit-read-only t))
                     (erase-buffer)
                     (insert "Title\n" (propertize (concat title "\n") 'tabulated-list-id "a1"))
                     (goto-char (point-min)))))
               "One")
              (should (eq shown-in list-window))
              (should (eq (selected-window) other))
              (with-current-buffer buffer
                (should (equal (tabulated-list-get-id) "a1"))
                (should (equal (get-text-property (window-point list-window) 'tabulated-list-id) "a1"))))
          (kill-buffer buffer))))))

(ert-deftest lispm-desktop-test-app-yeetube-thumbnail-stand-ins ()
  "Outside its window, a thumbnail's stand-in in Yeetube's table fits its
column whole, to be found once the thumbnail comes, and shows as blank
room of the thumbnail's size."
  (dlet ((yeetube-display-thumbnails-p t)
         (yeetube-thumbnail-size '(120 . 90)))
    (let ((format (lispm-desktop-app-yeetube--whole-stand-ins (vector (list "Thumbnail" 17 nil) (list "Title" 30 t)))))
      (should (= (nth 1 (aref format 0)) lispm-desktop-app-yeetube--stand-in-width))
      (should (= (nth 1 (aref format 1)) 30)))
    (let ((row (lispm-desktop-app-yeetube--blank-stand-in (list "a1" (vector "[[abcdefghijk.jpg]]" "Title")))))
      (should (equal (get-text-property 0 'display (aref (cadr row) 0)) '(space :width (120) :height (90))))
      (should (equal (substring-no-properties (aref (cadr row) 0)) "[[abcdefghijk.jpg]]")))))

(ert-deftest lispm-desktop-test-app-yeetube-saved ()
  "Whether videos were saved is read from Yeetube's file, again only once
the file changed."
  (let* ((user-emacs-directory (file-name-as-directory (make-temp-file "lispm-desktop-test-yeetube" t)))
         (file (expand-file-name "yeetube" user-emacs-directory))
         (lispm-desktop-app-yeetube--saved nil))
    (unwind-protect
        (progn
          (should-not (lispm-desktop-app-yeetube--saved-p))
          (with-temp-file file (insert "nil"))
          (should-not (lispm-desktop-app-yeetube--saved-p))
          (with-temp-file file (insert "((\"One\" . \"https://youtube.com/watch?v=a1\"))"))
          (set-file-times file (time-add nil 10))
          (should (lispm-desktop-app-yeetube--saved-p)))
      (delete-directory user-emacs-directory t))))

(ert-deftest lispm-desktop-test-app-yeetube-sheet-line ()
  "The line of Yeetube's dialog asks its question, then holds Cancel and
the button answering it, each clickable."
  (skip-unless (image-type-available-p 'svg))
  (let* ((line (lispm-desktop-app-yeetube-sheet-line "Save the video to watch later as:" "Save"))
         (commands (delq nil (mapcar (lambda (index)
                                       (when-let* ((map (get-text-property index 'keymap line)))
                                         (keymap-lookup map "<mouse-1>")))
                                     (number-sequence 0 (1- (length line)))))))
    (should (string-search "Save the video to watch later as:" line))
    (should (equal (seq-uniq commands)
                   '(lispm-desktop-app-yeetube-sheet-cancel lispm-desktop-app-yeetube-sheet-answer)))))

(ert-deftest lispm-desktop-test-app-yeetube-pages ()
  "Yeetube's buffer shows its home page before a search, a row for each
video found after, with Yeetube's id, so its own commands act on it."
  (skip-unless (image-type-available-p 'svg))
  (cl-letf (((symbol-function 'lispm-desktop-app-yeetube-page-thumbnail) #'ignore))
    (with-temp-buffer
      (setq-local lispm-desktop-app-yeetube--view 'home)
      (dlet ((yeetube-items nil))
        (lispm-desktop-app-yeetube-render))
      (should (eq (plist-get (lispm-desktop-app-yeetube--row (point-min)) :kind) 'message))
      (setq-local lispm-desktop-app-yeetube--view 'results)
      (dlet ((yeetube-items '((:id "a1" :title "One" :type video) (:id "b2" :title "Two" :type video))))
        (lispm-desktop-app-yeetube-render))
      (should (eq (plist-get (lispm-desktop-app-yeetube--row (point-min)) :kind) 'chips))
      (should (equal (tabulated-list-get-id) "a1"))
      (should (lispm-desktop-app-yeetube--position "b2")))))

(ert-deftest lispm-desktop-test-platinum-info-placards ()
  "A window's bottom shows each string its info returns on a placard of its
own, and none when it returns nil, not the buffer's name."
  (with-temp-buffer
    (rename-buffer "lispm-desktop-test-info" t)
    (setq-local lispm-desktop-platinum-info (lambda () '("Score 1" "Rows 2")))
    (let ((left (lispm-desktop-test--bottom-text (lispm-desktop-platinum-mode-line-left))))
      (should (string-search "Score 1" left))
      (should (string-search "Rows 2" left)))
    (setq-local lispm-desktop-platinum-info #'ignore)
    (should-not (string-search "lispm-desktop-test-info"
                               (lispm-desktop-test--bottom-text (lispm-desktop-platinum-mode-line-left))))))

(ert-deftest lispm-desktop-test-app-board-grid-hits ()
  "A board's grid is drawn as wide and tall as its cells and edges, and a
click plays the cell under it, nothing outside the cells."
  (let* ((played nil)
         (board (list :size 20 :click (lambda (row column) (setq played (list row column)))))
         (drawn (lispm-desktop-app-board-draw-grid board lispm-ui-current-palette
                                                   '((a b c) (d e f)) '(1 . 2)))
         (svg (car drawn))
         (hit (cdr drawn))
         (left (+ lispm-desktop-app-board-margin 6)))
    (should (= (dom-attr svg 'width) (+ (* 2 left) 60)))
    (should (= (dom-attr svg 'height) (+ (* 2 left) 40)))
    (funcall (funcall hit (+ left 45) (+ left 25)))
    (should (equal played '(1 2)))
    (should-not (funcall hit 2 2))
    (should-not (funcall hit (+ left 61) (+ left 5)))))

(ert-deftest lispm-desktop-test-app-board-waits-for-its-game ()
  "A board whose game cannot say yet what it shows is not drawn, and its
text stays in sight, rather than its commands failing."
  (with-temp-buffer
    (insert "text")
    (setq-local lispm-desktop-app-board (list :cells (lambda () (error "No board yet"))))
    (should-not (lispm-desktop-app-board--model))
    (lispm-desktop-app-board-refresh)
    (should-not lispm-desktop-app-board--overlay)))

(ert-deftest lispm-desktop-test-app-board-reads-text ()
  "Boards read their games' text by line and column, counted from 0."
  (with-temp-buffer
    (insert "abc\n  de\n")
    (should (eq (lispm-desktop-app-board-char 1 3) ?e))
    (should-not (lispm-desktop-app-board-char 1 9))
    (should-not (lispm-desktop-app-board-char 5 0))
    (should (equal (lispm-desktop-app-board-line-column (lispm-desktop-app-board-position 1 2)) '(1 . 2)))))

(ert-deftest lispm-desktop-test-app-games-5x5-cells ()
  "5x5's board shows its filled squares, and those a solution presses
while it holds."
  (require '5x5)
  (let ((5x5-grid (vector (vector t nil) (vector nil t)))
        (5x5-grid-size 2)
        (5x5-moves 3)
        (5x5-solver-output nil))
    (should (equal (lispm-desktop-app-games--5x5-cells) '((on off) (off on))))
    (setq 5x5-solver-output (list 3 (cons 0 (vector (vector nil t) (vector nil nil)))))
    (should (equal (lispm-desktop-app-games--5x5-cells) '((on off-hint) (off on))))
    (setq 5x5-moves 4)
    (should (equal (lispm-desktop-app-games--5x5-cells) '((on off) (off on))))))

(ert-deftest lispm-desktop-test-app-games-gomoku-cells ()
  "Gomoku's board shows the stones of both players, the last one marked."
  (require 'gomoku)
  (let* ((gomoku-board-width 3)
         (gomoku-board-height 2)
         (gomoku-board (make-vector (* 4 4) 0))
         (gomoku-game-history (list (cons (gomoku-xy-to-index 3 2) 0))))
    (aset gomoku-board (gomoku-xy-to-index 1 1) 1)
    (aset gomoku-board (gomoku-xy-to-index 3 2) 6)
    (should (equal (lispm-desktop-app-games--gomoku-cells) '((x empty empty) (empty empty o-last))))))

(ert-deftest lispm-desktop-test-app-games-blackbox-cells ()
  "Blackbox's board is its box in its edges: what came out where it was
shot into, the balls guessed, the corners blank."
  (require 'blackbox)
  (with-temp-buffer
    (let ((bb-board nil) (bb-balls-placed nil))
      (bb-insert-board)
      (let ((inhibit-read-only t))
        (bb-goto '(-1 . 2))
        (delete-char 1)
        (insert "H")
        (bb-goto '(3 . 4))
        (delete-char 1)
        (insert "O"))
      (let ((cells (lispm-desktop-app-games--blackbox-cells)))
        (should (eq (nth 0 (nth 0 cells)) 'corner))
        (should (equal (nth 0 (nth 3 cells)) '(edge . "H")))
        (should (equal (nth 1 (nth 0 cells)) '(edge)))
        (should (eq (nth 4 (nth 5 cells)) 'ball))
        (should (eq (nth 1 (nth 1 cells)) 'empty))))))

(ert-deftest lispm-desktop-test-app-games-mpuz-cells ()
  "Mpuz's multiplication shows each square's letter, or its digit once
found, the times sign beside the multiplier."
  (require 'mpuz)
  (let ((mpuz-board (make-vector 10 nil))
        (mpuz-digit-to-letter (vector 9 8 7 6 5 4 3 2 1 0))
        (mpuz-found-digits (make-bool-vector 10 nil))
        (mpuz-trivial-digits (make-bool-vector 10 nil)))
    (aset mpuz-board 3 '((2 . 9) (10 . 1)))
    (aset mpuz-found-digits 5 t)
    (aset mpuz-board 5 '((4 . 7)))
    (let ((cells (lispm-desktop-app-games--mpuz-cells)))
      (should (equal (nth 4 (nth 0 cells)) '("G" unsolved)))
      (should (equal (nth 0 (nth 4 cells)) '("G" unsolved)))
      (should (equal (nth 3 (nth 1 cells)) '("5" solved)))
      (should (equal (nth 2 (nth 1 cells)) '("×" sign))))))

(ert-deftest lispm-desktop-test-app-skins-calculator-entry ()
  "The Calculator's keypad types a number into its display: one point at
most, the sign changed in front, the last digit taken back."
  (with-temp-buffer
    (dolist (key '("1" "." "." "5"))
      (lispm-desktop-app-skins-calc-press key))
    (should (equal lispm-desktop-app-skins--calc-entry "1.5"))
    (lispm-desktop-app-skins-calc-press 'sign)
    (should (equal lispm-desktop-app-skins--calc-entry "-1.5"))
    (lispm-desktop-app-skins-calc-press 'delete)
    (should (equal lispm-desktop-app-skins--calc-entry "-1."))
    (lispm-desktop-app-skins-calc-press 'clear)
    (should (equal lispm-desktop-app-skins--calc-entry ""))))

(provide 'lispm-desktop-test-interface-and-yeetube)
;;; lispm-desktop-test-interface-and-yeetube.el ends here
