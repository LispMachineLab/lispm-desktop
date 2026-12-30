;;; lispm-desktop-test-display-and-frames.el --- Display and frames tests  -*- lexical-binding: t; -*-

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

;;;; lispm-desktop-display

(ert-deftest lispm-desktop-test-display-socket ()
  "Each init directory has a socket of its own, short enough for one."
  (let ((temporary-file-directory "/var/folders/xy/abcdefghijklmnopqrstuvwxyz/T/"))
    (let ((one (let ((user-emacs-directory "~/.lispm/lispm-desktop/")) (lispm-desktop-display-socket)))
          (two (let ((user-emacs-directory "~/.emacs.d/")) (lispm-desktop-display-socket))))
      (should (string-prefix-p temporary-file-directory one))
      (should-not (equal one two))
      (should (< (length one) 104)))))

(ert-deftest lispm-desktop-test-display-backend-socket ()
  "A hidden backend and ordinary Emacs never claim the same socket."
  (let* ((user-emacs-directory "/some/init/")
         (command-line-args '("emacs"))
         (ordinary (lispm-desktop-display-socket))
         (backend (lispm-desktop-display-socket t)))
    (should-not (equal ordinary backend))
    (let ((command-line-args '("emacs" "--lispm-hidden" "--lispm-app-backend")))
      (should (lispm-desktop-display-backend-p))
      (should (equal (lispm-desktop-display-socket) backend)))
    (should (equal (lispm-desktop-display-socket) ordinary))))

(ert-deftest lispm-desktop-test-standalone-private-runtime ()
  "The runtime has its own identity, resources and explicit init directory,
and is staged unsigned until sealed."
  (let* ((root (make-temp-file "lispm-test-runtime" t))
         (source (expand-file-name "Emacs.app" root))
         (invocation-name "Emacs")
         (invocation-directory (expand-file-name "Contents/MacOS/" source))
         (user-emacs-directory (expand-file-name "init/" root))
         (command-line-args '("emacs"))
         (host (expand-file-name "build/lispm-app" root)))
    (unwind-protect
        (progn
          (make-directory invocation-directory t)
          (make-directory (expand-file-name "Contents/Resources" source) t)
          (make-directory (expand-file-name "Contents/Frameworks" source) t)
          (write-region "runtime" nil (expand-file-name "Emacs" invocation-directory) nil 'silent)
          (set-file-modes (expand-file-name "Emacs" invocation-directory) #o755)
          (write-region "framework" nil (expand-file-name "Contents/Frameworks/libx.dylib" source) nil 'silent)
          (write-region "<?xml version=\"1.0\"?><plist version=\"1.0\"><dict>
<key>CFBundleIdentifier</key><string>org.gnu.Emacs</string>
<key>CFBundleExecutable</key><string>Emacs</string>
<key>CFBundleName</key><string>Emacs</string>
<key>NSPrincipalClass</key><string>EmacsApp</string>
<key>CFBundleDocumentTypes</key><array/>
<key>NSServices</key><array/>
</dict></plist>" nil (expand-file-name "Contents/Info.plist" source) nil 'silent)
          (pcase-let ((`(,arguments . ,new) (lispm-desktop-standalone--backend (list source) host)))
            (let* ((bundle (car arguments))
                   (target (expand-file-name "Contents/MacOS/Emacs" (concat (directory-file-name bundle) ".new"))))
              (should-not (equal bundle source))
              ;; Staged: not in place until sealed.
              (should-not (file-exists-p bundle))
              (should new)
              (should (file-executable-p target))
              (should-not (file-symlink-p target))
              ;; Copied, not linked: codesign seals no bundle that links out.
              (dolist (name '("Contents/Resources" "Contents/Frameworks"))
                (should (file-directory-p (expand-file-name name new)))
                (should-not (file-symlink-p (expand-file-name name new))))
              (should (equal (with-temp-buffer
                               (insert-file-contents (expand-file-name "Contents/Frameworks/libx.dylib" new))
                               (buffer-string))
                             "framework"))
              (should (equal (cdr arguments)
                             (list "--lispm-hidden" "--lispm-app-backend"
                                   (concat "--init-directory=" user-emacs-directory))))
              (with-temp-buffer
                (insert-file-contents (expand-file-name "Contents/Info.plist" new))
                (should (search-forward "org.lispmachinelab.lispm.runtime." nil t))
                (should-not (search-forward "org.gnu.Emacs" nil t))
                (goto-char (point-min))
                (should (search-forward "EmacsApp" nil t))
                (should-not (search-forward "NSServices" nil t)))
              ;; Where it was made from, so a runtime knows Emacs from itself.
              (should (equal (lispm-desktop-standalone--made-from new) (file-truename source)))
              ;; Sealed and put in place, it stays as it is.
              (rename-file new bundle)
              (let ((before (file-attribute-modification-time
                             (file-attributes (expand-file-name "Contents/MacOS/Emacs" bundle)))))
                (should (equal (lispm-desktop-standalone--backend (list source) host)
                               (cons arguments nil)))
                (should (equal before (file-attribute-modification-time
                                       (file-attributes (expand-file-name "Contents/MacOS/Emacs" bundle))))))
              (let ((command-line-args '("emacs" "--lispm-app-backend"))
                    (invocation-directory (expand-file-name "Contents/MacOS/" bundle)))
                (should (equal (car (lispm-desktop-standalone--emacs)) (file-truename source)))))))
      (delete-directory root t))))

(ert-deftest lispm-desktop-test-standalone-private-runtime-sealed ()
  "A private runtime made anew is signed before it takes its place, and the
applications are made from it only once signed."
  (lispm-desktop-test--with-exec ran
    (let* ((root (make-temp-file "lispm-test-runtime-seal" t))
           (source (expand-file-name "Emacs.app" root))
           (invocation-name "Emacs")
           (host (expand-file-name "build/lispm-app" root))
           (bundle (expand-file-name "LispM Runtime.app" (file-name-directory host)))
           (new (concat (directory-file-name bundle) ".new"))
           (user-emacs-directory (expand-file-name "init/" root))
           (lispm-desktop-standalone-launchers t)
           (lispm-desktop-standalone--syncing nil)
           (syncs nil))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "Contents/MacOS" source) t)
            (write-region "runtime" nil (expand-file-name "Contents/MacOS/Emacs" source) nil 'silent)
            (set-file-modes (expand-file-name "Contents/MacOS/Emacs" source) #o755)
            (write-region "<plist version=\"1.0\"><dict></dict></plist>" nil
                          (expand-file-name "Contents/Info.plist" source) nil 'silent)
            (cl-letf (((symbol-function 'lispm-desktop-standalone-unsupported) #'ignore)
                      ((symbol-function 'lispm-desktop-standalone--emacs) (lambda () (list source)))
                      ((symbol-function 'lispm-desktop-display-executable) (lambda () host))
                      ((symbol-function 'lispm-desktop-standalone--sync-apps)
                       (lambda (emacs executable) (push (list 'apps emacs executable) syncs))))
              (lispm-desktop-standalone-sync)
              (pcase-let ((`(,program ,args ,answer) (car ran)))
                (should (equal program "codesign"))
                (should (equal args (list "--force" "--sign" "-" new)))
                ;; Not in place until sealed.
                (should-not (file-exists-p bundle))
                (should-not syncs)
                (funcall answer 0 "" ""))
              (should (file-directory-p bundle))
              (should-not (file-exists-p new))
              (should (equal (car syncs)
                             (list 'apps (list (directory-file-name bundle) "--lispm-hidden"
                                               "--lispm-app-backend"
                                               (concat "--init-directory=" user-emacs-directory))
                                   host)))
              ;; Nothing to make again: the runtime is sealed already.
              (setq syncs nil)
              (lispm-desktop-standalone-sync)
              (should (= (length ran) 1))
              (should (= (length syncs) 1))))
        (delete-directory root t)))))

(ert-deftest lispm-desktop-test-display-build-plan ()
  "The display is built with clang from its two sources, the module with
this Emacs's header, in a directory named by what it is built from."
  (let ((lispm-desktop-display-directory "/cache/display/"))
    (cl-letf (((symbol-function 'executable-find) (lambda (program) (and (equal program "xcrun") "/usr/bin/xcrun")))
              ((symbol-function 'lispm-desktop-display--module-header) (lambda () "/emacs/include/")))
      (let ((system-type 'gnu/linux))
        (should-not (lispm-desktop-display--build-plan)))
      (let* ((system-type 'darwin)
             (plan (lispm-desktop-display--build-plan))
             (commands (plist-get plan :commands)))
        (should (string-match-p "\\`/cache/display/[0-9a-f]\\{16\\}/\\'" (plist-get plan :directory)))
        (should (string-suffix-p "/lispm-desktop-display.dylib" (plist-get plan :module)))
        (should (string-suffix-p "/lispm-app" (plist-get plan :executable)))
        (should (member "-dynamiclib" (car commands)))
        (should (member "/emacs/include/" (car commands)))
        (should (string-suffix-p "display.m" (car (last (car commands)))))
        (should (string-suffix-p "app.m" (car (last (cadr commands)))))
        (should-not (lispm-desktop-display--built-p plan))))))

(ert-deftest lispm-desktop-test-display-keys ()
  "A key from an application's process is Emacs's own event: Option is
Meta, Command is Super, and keys that are no characters keep Shift."
  (cl-flet ((key (key &rest mods)
              (lispm-desktop-display--key (list :key key :mods mods))))
    (should (eq (key "a") ?a))
    (should (eq (key "a" "control") ?\C-a))
    (should (eq (key "x" "meta") ?\M-x))
    (should (eq (key "c" "super") ?\s-c))
    (should (eq (key "left") 'left))
    (should (eq (key "left" "shift") 'S-left))
    (should (eq (key "return" "meta") 'M-return))
    (should (eq (key "backspace") 'backspace))))

(defmacro lispm-desktop-test--with-display-client (&rest body)
  "Run BODY with `client' a process standing for an application's, nothing
it is sent sent anywhere, and the events it brings in `unread-command-events'."
  (declare (indent 0))
  `(let ((client (make-pipe-process :name " lispm-desktop-test-client" :noquery t))
         (unread-command-events nil)
         (sent nil))
     (unwind-protect
         (cl-letf (((symbol-function 'lispm-desktop-display--send)
                    (lambda (_client &rest message) (push message sent)))
                   ((symbol-function 'lispm-desktop-display--keyboard) #'ignore))
           ,@body)
       (delete-process client))))

(ert-deftest lispm-desktop-test-display-filter-lines ()
  "What a process says comes in lines of JSON, which may arrive split."
  (lispm-desktop-test--with-display-client
    (let ((handled nil))
      (cl-letf (((symbol-function 'lispm-desktop-display--handle)
                 (lambda (_client message) (push message handled))))
        (lispm-desktop-display--filter client "{\"op\":\"te")
        (should-not handled)
        (lispm-desktop-display--filter client "xt\",\"text\":\"λ\"}\n{\"op\":\"focus\",\"on\":false}\n{")
        (should (equal (reverse handled) '((:op "text" :text "λ") (:op "focus" :on nil))))
        (should (equal (process-get client :pending) "{"))))))

(ert-deftest lispm-desktop-test-display-handle ()
  "Keys and text become events at once; what may show something comes as a
special event of its own, run from the command loop."
  (lispm-desktop-test--with-display-client
    (lispm-desktop-display--handle client '(:op "open" :app "tetris" :pid 42))
    (should (eq (process-get client :app) 'tetris))
    (lispm-desktop-display--handle client '(:op "text" :text "hé"))
    (lispm-desktop-display--handle client '(:op "key" :key "g" :mods ("control")))
    (lispm-desktop-display--handle client '(:op "menu" :id 3))
    (lispm-desktop-display--handle client '(:op "quit"))
    (should (equal unread-command-events
                   (list (list 'lispm-desktop-display-open client) ?h ?é ?\C-g
                         (list 'lispm-desktop-display-menu client 3)
                         (list 'lispm-desktop-display-quit client))))
    (dolist (event '(lispm-desktop-display-open lispm-desktop-display-menu
                     lispm-desktop-display-quit lispm-desktop-display-desktop))
      (let ((special-event-map (make-sparse-keymap)))
        (lispm-desktop-display--bind-events)
        (should (lookup-key special-event-map (vector event)))))))

(ert-deftest lispm-desktop-test-display-fractional-position ()
  "AppKit's fractional coordinates become nonnegative integer pixels."
  (let ((frame (selected-frame)) (positions nil))
    (cl-letf (((symbol-function 'lispm-desktop-display--frame-at)
               (lambda (_client x y) (cons frame (cons x y))))
              ((symbol-function 'posn-at-x-y)
               (lambda (x y target)
                 (should (fixnump x))
                 (should (fixnump y))
                 (should (eq target frame))
                 (push (list x y) positions))))
      (lispm-desktop-display--posn nil 12.5 18.75)
      (lispm-desktop-display--posn nil -0.5 -2.25)
      (lispm-desktop-display--posn nil 12 18)
      (should (equal (reverse positions) '((12 18) (0 0) (12 18)))))))

(ert-deftest lispm-desktop-test-display-fractional-mouse-and-wheel ()
  "Clicks and wheel messages use the real integer position conversion."
  (lispm-desktop-test--with-display-client
    (let ((frame (selected-frame)) (position '(position)))
      (cl-letf (((symbol-function 'lispm-desktop-display--frame-at)
                 (lambda (_client x y) (cons frame (cons x y))))
                ((symbol-function 'posn-at-x-y)
                 (lambda (x y _frame)
                   (should (fixnump x))
                   (should (fixnump y))
                   position)))
        (dolist (kind '("down" "up"))
          (lispm-desktop-display--handle
           client (list :op "mouse" :kind kind :button 1 :x 12.5 :y 18.75 :clicks 1)))
        (lispm-desktop-display--handle client '(:op "wheel" :x 12.5 :y 18.75 :lines 1))
        (should (equal unread-command-events
                       `((down-mouse-1 ,position) (mouse-1 ,position) (wheel-up ,position))))))))

(ert-deftest lispm-desktop-test-display-mouse ()
  "A press is a down event, a release where it was a click, double and
triple too, a release elsewhere a drag; motion counts while pressed."
  (lispm-desktop-test--with-display-client
    (cl-letf (((symbol-function 'lispm-desktop-display--posn) (lambda (_client x y) (list 'posn x y))))
      (cl-flet ((mouse (kind x y &optional clicks &rest mods)
                  (lispm-desktop-display--mouse client (list :kind kind :button 1 :x x :y y
                                                             :clicks (or clicks 1) :mods mods))))
        (mouse "move" 1 1)
        (should-not unread-command-events)
        (mouse "down" 10 10)
        (mouse "up" 11 10)
        (should (equal unread-command-events '((down-mouse-1 (posn 10 10)) (mouse-1 (posn 11 10)))))
        (setq unread-command-events nil)
        (mouse "down" 10 10 2)
        (mouse "up" 10 10 2)
        (should (equal unread-command-events '((double-down-mouse-1 (posn 10 10))
                                               (double-mouse-1 (posn 10 10)))))
        (setq unread-command-events nil)
        (mouse "down" 10 10 1 "control")
        (mouse "move" 30 40)
        (mouse "up" 30 40 1 "control")
        (should (equal unread-command-events '((C-down-mouse-1 (posn 10 10))
                                               (mouse-movement (posn 30 40))
                                               (C-drag-mouse-1 (posn 10 10) (posn 30 40)))))))))

(ert-deftest lispm-desktop-test-display-menus ()
  "The application's menus go to its process as JSON, each item numbered,
its action kept for when the process says it was chosen."
  (lispm-desktop-test--with-display-client
    (process-put client :menu-count 0)
    (let ((items (lispm-desktop-display--menu-items
                  client
                  (lambda ()
                    `((:label "New Game" :action tetris-start-game :key "n")
                      separator
                      (:label "Pause" :action ignore :enabled nil :checked t)
                      (:label "More" :submenu ((:label "Deeper" :action identity))))))))
      (should (equal (aref items 0) '(:id 1 :label "New Game" :enabled t :checked :false :key "n")))
      (should (equal (aref items 1) '(:separator t)))
      (should (equal (plist-get (aref items 2) :enabled) :false))
      (should (equal (plist-get (aref items 2) :checked) t))
      (should (equal (aref (plist-get (aref items 3) :items) 0)
                     '(:id 4 :label "Deeper" :enabled t :checked :false)))
      (should (eq (alist-get 1 (process-get client :menu-actions)) 'tetris-start-game))
      (should (json-serialize (list :op "menus" :menus (vector (list :title "Game" :items items))))))))

(ert-deftest lispm-desktop-test-display-labels ()
  "The application menu of a process speaks LispM's language."
  (let ((lispm-desktop-apps '((tetris :name "Tetris"))))
    (should (equal (lispm-desktop-display--labels 'tetris)
                   '(:about "About Tetris" :desktop "Show Desktop" :hide "Hide Tetris" :quit "Quit Tetris")))))

(ert-deftest lispm-desktop-test-display-drag ()
  "A window drawn in an application's process moves as the computer's
windows do, its process dragging it; others, and growing, as before."
  (lispm-desktop-test--with-display-client
    (let ((dragged nil))
      (cl-letf (((symbol-function 'lispm-desktop-display--client-of)
                 (lambda (frame) (and (eq frame 'exported) client))))
        (process-put client :down '(1 0 0 posn))
        (should-not (lispm-desktop-display--drag-outline (lambda (&rest _) (setq dragged t)) 'exported 'move))
        (should-not dragged)
        (should (equal sent '((:op "drag"))))
        (should-not (process-get client :down))
        (lispm-desktop-display--drag-outline
         (lambda (&rest args) (setq dragged args)) 'exported 'grow 'press)
        (should (equal dragged '(exported grow press)))
        (lispm-desktop-display--drag-outline
         (lambda (&rest args) (setq dragged args)) 'other 'move 'press)
        (should (equal dragged '(other move press)))))))

;;;; lispm-desktop-frame

(defmacro lispm-desktop-test--with-frame-clock (&rest body)
  "Run BODY with a frame clock of its own, no client added yet, and leave
no timer of it behind."
  (declare (indent 0))
  `(let ((lispm-desktop-frame--clients nil)
         (lispm-desktop-frame--due nil)
         (lispm-desktop-frame--timer nil)
         (lispm-desktop-frame--last 0)
         (lispm-desktop-frame-last-error nil))
     (unwind-protect (progn ,@body)
       (when lispm-desktop-frame--timer
         (cancel-timer lispm-desktop-frame--timer)))))

(ert-deftest lispm-desktop-test-frame-clients-run-by-depth ()
  "A frame calls its due clients by ascending depth, those of one depth in
the order they were first added, each with the frame's deadline: its
start plus the budget.  A client added again keeps its place; one not due
is not called, and a name that is no client is never due."
  (lispm-desktop-test--with-frame-clock
    (let ((calls nil)
          (lispm-desktop-frame-budget 0.25))
      (cl-flet ((client (name) (lambda (deadline) (push (cons name deadline) calls) nil)))
        (lispm-desktop-frame-add-client 'late (client 'late) 10)
        (lispm-desktop-frame-add-client 'one (client 'one))
        (lispm-desktop-frame-add-client 'two (client 'two))
        (lispm-desktop-frame-add-client 'early (client 'early) -5)
        (lispm-desktop-frame-add-client 'idle (client 'idle) 0)
        (lispm-desktop-frame-add-client 'one (client 'one-again) 0)
        (should (equal (mapcar #'car lispm-desktop-frame--clients) '(early one two idle late)))
        (dolist (name '(late two one early))
          (should (eq (lispm-desktop-frame-request name) name)))
        (should-not (lispm-desktop-frame-request 'nobody))
        (should-not (memq 'nobody lispm-desktop-frame--due))
        (should (timerp lispm-desktop-frame--timer))
        (cl-letf (((symbol-function 'input-pending-p) #'ignore))
          (lispm-desktop-frame--tick))
        (should (equal (mapcar #'car (reverse calls)) '(early one-again two late)))
        (should (equal (delete-dups (mapcar #'cdr calls))
                       (list (+ lispm-desktop-frame--last 0.25))))
        (should-not lispm-desktop-frame--due)
        (should-not lispm-desktop-frame--timer)))))

(ert-deftest lispm-desktop-test-frame-interval ()
  "A frame comes no sooner than the interval after the last, and one timer
serves every client asking for it."
  (lispm-desktop-test--with-frame-clock
    (let ((delays nil)
          (lispm-desktop-frame-interval 0.5))
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (delay &rest _) (push delay delays) (timer-create)))
                ((symbol-function 'input-pending-p) #'ignore))
        (lispm-desktop-frame-add-client 'a #'ignore)
        (lispm-desktop-frame-add-client 'b #'ignore)
        (lispm-desktop-frame-request 'a)
        (lispm-desktop-frame-request 'b)
        (should (equal delays '(0)))
        (lispm-desktop-frame--tick)
        (lispm-desktop-frame-request 'a)
        (should (= (length delays) 2))
        (should (< 0.4 (car delays) 0.5001))))))

(ert-deftest lispm-desktop-test-frame-gives-way-to-keys ()
  "The first due client of a frame runs while a key is waiting, as it
gives way itself; those after it wait, due, for a frame with no key
waiting."
  (lispm-desktop-test--with-frame-clock
    (let ((calls nil)
          (waiting t))
      (lispm-desktop-frame-add-client 'first (lambda (_) (push 'first calls) nil))
      (lispm-desktop-frame-add-client 'second (lambda (_) (push 'second calls) nil) 1)
      (lispm-desktop-frame-add-client 'third (lambda (_) (push 'third calls) nil) 2)
      (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) waiting)))
        (lispm-desktop-frame-request 'first)
        (lispm-desktop-frame-request 'third)
        (lispm-desktop-frame--tick)
        (should (equal calls '(first)))
        (should (equal lispm-desktop-frame--due '(third)))
        (should lispm-desktop-frame--timer)
        ;; The first due client of this frame is the second.
        (lispm-desktop-frame-request 'second)
        (lispm-desktop-frame--tick)
        (should (equal calls '(second first)))
        (should (equal lispm-desktop-frame--due '(third)))
        (setq waiting nil)
        (lispm-desktop-frame--tick)
        (should (equal calls '(third second first)))
        (should-not lispm-desktop-frame--due)
        (should-not lispm-desktop-frame--timer)))))

(ert-deftest lispm-desktop-test-frame-keeps-its-budget ()
  "Once a frame's deadline has passed, the clients after the first wait,
due, for the next frame."
  (lispm-desktop-test--with-frame-clock
    (let ((calls nil)
          (lispm-desktop-frame-budget 0.001))
      (lispm-desktop-frame-add-client 'slow (lambda (deadline)
                                             (push 'slow calls)
                                             (while (<= (float-time) deadline))
                                             nil))
      (lispm-desktop-frame-add-client 'next (lambda (_) (push 'next calls) nil) 1)
      (cl-letf (((symbol-function 'input-pending-p) #'ignore))
        (lispm-desktop-frame-request 'slow)
        (lispm-desktop-frame-request 'next)
        (lispm-desktop-frame--tick)
        (should (equal calls '(slow)))
        (should (equal lispm-desktop-frame--due '(next)))
        (lispm-desktop-frame--tick)
        (should (equal calls '(next slow)))))))

(ert-deftest lispm-desktop-test-frame-client-with-work-left ()
  "A client returning non-nil has work left: it is due again and called in
the next frame, until it returns nil."
  (lispm-desktop-test--with-frame-clock
    (let ((left 2)
          (calls 0))
      (lispm-desktop-frame-add-client 'work (lambda (_)
                                             (setq calls (1+ calls))
                                             (> (setq left (1- left)) 0)))
      (lispm-desktop-frame-request 'work)
      (cl-letf (((symbol-function 'input-pending-p) #'ignore))
        (lispm-desktop-frame--tick)
        (should (= calls 1))
        (should (equal lispm-desktop-frame--due '(work)))
        (should lispm-desktop-frame--timer)
        (lispm-desktop-frame--tick)
        (should (= calls 2))
        (should-not lispm-desktop-frame--due)
        (should-not lispm-desktop-frame--timer)
        (lispm-desktop-frame--tick)
        (should (= calls 2))))))

(ert-deftest lispm-desktop-test-frame-client-errors-stay-its-own ()
  "A client's error is reported and kept; the other clients of the frame
still run, and the failing client is not due again for it."
  (lispm-desktop-test--with-frame-clock
    (let ((calls nil)
          (messages nil))
      (lispm-desktop-frame-add-client 'broken (lambda (_) (push 'broken calls) (error "Out of order")))
      (lispm-desktop-frame-add-client 'fine (lambda (_) (push 'fine calls) nil) 1)
      (cl-letf (((symbol-function 'input-pending-p) #'ignore)
                ((symbol-function 'message)
                 (lambda (&rest args) (push (apply #'format-message args) messages))))
        (lispm-desktop-frame-request 'broken)
        (lispm-desktop-frame-request 'fine)
        (lispm-desktop-frame--tick)
        (should (equal calls '(fine broken)))
        (should (equal lispm-desktop-frame-last-error '(broken error "Out of order")))
        (should (string-match-p "broken.*Out of order" (car messages)))
        (should-not lispm-desktop-frame--due)
        (should-not lispm-desktop-frame--timer)
        (lispm-desktop-frame--tick)
        (should (equal calls '(fine broken)))))))

(ert-deftest lispm-desktop-test-frame-remove-client ()
  "A client removed is called no more and its request is forgotten; the
timer goes with the last client due, and a client that removes itself
while it runs stays removed."
  (lispm-desktop-test--with-frame-clock
    (let ((calls nil))
      (lispm-desktop-frame-add-client 'a (lambda (_) (push 'a calls) nil))
      (lispm-desktop-frame-add-client 'b (lambda (_) (push 'b calls) nil))
      (lispm-desktop-frame-request 'a)
      (lispm-desktop-frame-request 'b)
      (let ((timer lispm-desktop-frame--timer))
        (lispm-desktop-frame-remove-client 'a)
        (should (eq lispm-desktop-frame--timer timer))
        (should (memq timer timer-list))
        (lispm-desktop-frame-remove-client 'b)
        (should-not lispm-desktop-frame--timer)
        (should-not (memq timer timer-list)))
      (should-not lispm-desktop-frame--due)
      (should-not lispm-desktop-frame--clients)
      (should-not (lispm-desktop-frame-request 'a))
      (should-not lispm-desktop-frame--timer)
      (lispm-desktop-frame-add-client 'once (lambda (_)
                                             (push 'once calls)
                                             (lispm-desktop-frame-remove-client 'once)
                                             t))
      (lispm-desktop-frame-request 'once)
      (cl-letf (((symbol-function 'input-pending-p) #'ignore))
        (lispm-desktop-frame--tick))
      (should (equal calls '(once)))
      (should-not lispm-desktop-frame--due)
      (should-not lispm-desktop-frame--timer))))

(ert-deftest lispm-desktop-test-frame-clock-has-the-terminals ()
  "Terminals are the clock's client `terminals', at depth 0, and their
frame settings of before are the clock's."
  (should (equal (assq 'terminals (default-value 'lispm-desktop-frame--clients))
                 (list 'terminals #'lispm-desktop-term--draw 0)))
  (let ((lispm-desktop-term-frame-budget 0.5)
        (lispm-desktop-term-frame-interval 0.25))
    (should (= lispm-desktop-frame-budget 0.5))
    (should (= lispm-desktop-frame-interval 0.25))))

(provide 'lispm-desktop-test-display-and-frames)
;;; lispm-desktop-test-display-and-frames.el ends here
